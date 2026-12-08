;;;; unlike.lisp --- Scanned words unlike the rest, bands of paper set apart, scans read.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A scanned page's words are set beside their neighbours, in their line and
;;;; in the lines about it, for their ink, edges, paper and where they sit; a word
;;;; unlike all of them is named. Bands of rows whose paper stands apart are
;;;; found and read again with their paper lifted. Each scanned picture of a page
;;;; is read once into a SCAN-PICTURE.

(in-package #:palimpsest)

;;; Words unlike the rest

(declaim (inline nth-least))
(defun nth-least (values count k)
  "The Kth least (from 0) of the first COUNT numbers of VALUES, a vector,
found by setting them in order in place as far as it needs: VALUES's first
COUNT are left in another order."
  (declare (type vector values) (type fixnum count k))
  (let ((low 0) (high (1- count)))
    (declare (type fixnum low high))
    (loop
      (when (>= low high) (return (aref values k)))
      (let ((pivot (aref values (ash (+ low high) -1))) (i low) (j high))
        (declare (type fixnum i j))
        (loop while (<= i j)
              do (loop while (< (aref values i) pivot) do (incf i))
                 (loop while (> (aref values j) pivot) do (decf j))
                 (when (<= i j)
                   (rotatef (aref values i) (aref values j))
                   (incf i) (decf j)))
        (cond ((<= k j) (setf high j))
              ((>= k i) (setf low i))
              (t (return (aref values k))))))))

(defun median-of (values &key (even :upper))
  "The middle of VALUES, a list of numbers: of an even count, the upper of
the two middle ones, or with EVEN :mean, halfway between them; NIL for
none."
  (let ((count (length values)))
    (declare (type fixnum count))
    (flet ((middle (vector)
             (declare (type simple-vector vector))
             (let* ((k (floor count 2)) (upper (nth-least vector count k)))
               (if (or (oddp count) (eq even :upper))
                   upper
                   ;; the lower middle is the greatest of those the selection left before the upper one
                   (/ (+ upper (loop for i below k maximize (svref vector i))) 2)))))
      (cond ((zerop count) nil)
            ((<= count 4096)
             (let ((vector (make-array count)))
               (declare (dynamic-extent vector))
               (middle (replace vector values))))
            (t (middle (replace (make-array count) values)))))))

(defparameter *scan-measures*
  '((:offset word-box-baseline 1.5 5 "a ~a baseline" "higher" "lower")
    (:turn word-box-slope 1.5 4 "turned ~a" "anticlockwise" "clockwise")
    (:ink word-box-ink 30 6 "~a ink" "darker" "lighter")
    (:edges word-box-edges 0.25 6 "~a edges" "sharper" "softer")
    (:noise word-box-noise 4 6 "~a paper" "cleaner" "noisier")
    (:character glyph-foot 0.25 26.0 "a character set ~a" "higher" "lower"))
  "What is measured of each word of a scan, and how it is judged (UNLIKE-WORDS).
It holds its key, and what is measured (its baseline, set beside its neighbours'
to tell how far it sits off its line; its slope, set beside its line's to tell
how far it is turned; its ink, edges and paper; and the foot of each of its
characters, set beside its neighbours' on its line by CHARACTERS-UNLIKE). It
holds the least difference from what its neighbours say that counts, in grey
levels, pixels or degrees. It holds how many times as far from it as the page's
words (or characters) typically are from theirs a word must be. And it holds its
words: how a word unlike the rest is said to be, ~a standing for what a word
with less, and with more, of it is. :OFFSET, :TURN and :CHARACTER tell where a
word sits, the others how it looks (*SCAN-LOOKS*). See doc/measures.org.")

(defparameter *scan-neighbours* 3
  "How many words on each side of a word, the nearest first, it is set
beside in its line (UNLIKE-WORDS).")

(defparameter *scan-lines-about* 2
  "How many lines above a word's line, and how many below, give the shape
of its line between it and its neighbours, where it sits (UNLIKE-WORDS).")

(declaim (inline word-centre))
(defun word-centre (word)
  "The column across the middle of WORD."
  (* 0.5d0 (+ (word-box-x0 word) (word-box-x1 word))))

(defun scan-lines (words)
  "WORDS (WORD-BOXes) in their lines, as a vector of lines from the top of
the page down, each a vector of its words from left to right: the words of
one column of the page and one top, so that the lines of two columns are
never one."
  (let ((lines (make-hash-table :test 'equal)))
    (dolist (word words) (push word (gethash (cons (word-box-column word) (word-box-y0 word)) lines)))
    (sort (coerce (loop for line being the hash-values of lines
                        collect (sort (coerce line 'simple-vector) #'< :key #'word-centre))
                  'simple-vector)
          (lambda (a b)
            (let ((a (svref a 0)) (b (svref b 0)))
              (or (< (word-box-y0 a) (word-box-y0 b))
                  (and (= (word-box-y0 a) (word-box-y0 b)) (< (word-box-column a) (word-box-column b)))))))))

(defun line-points (line value usable)
  "The points of LINE (a vector of words from left to right) that tell its
shape by VALUE (a function of a word): each (CENTRE . VALUE) of its words
that are USABLE (a function of a word), from left to right."
  (coerce (loop for word across line
                when (funcall usable word) collect (cons (word-centre word) (float (funcall value word) 1d0)))
          'simple-vector))

(declaim (inline line-at))
(defun line-at (points x)
  "What a line of POINTS (from LINE-POINTS) gives at column X: read in a
straight line between the two points about it; NIL left of the first or
right of the last."
  (declare (type simple-vector points))
  (let ((n (length points)) (x (float x 1d0)))
    (declare (type fixnum n) (type double-float x))
    (flet ((at (i) (the double-float (car (svref points i))))
           (value (i) (the double-float (cdr (svref points i)))))
      (declare (inline at value))
      (when (and (plusp n) (<= (at 0) x (at (1- n))))
        (let ((lo 0) (hi (1- n)))
          (declare (type fixnum lo hi))
          ;; the last point at or left of X, LO
          (loop while (< lo hi)
                do (let ((mid (ceiling (+ lo hi) 2)))
                     (if (<= (at mid) x) (setf lo mid) (setf hi (1- mid)))))
          (if (or (= lo (1- n)) (= (at lo) x))
              (value lo)
              (+ (value lo) (* (- (value (1+ lo)) (value lo)) (/ (- x (at lo)) (- (at (1+ lo)) (at lo)))))))))))

(defun lines-about (all at)
  "The lines of ALL (a vector of LINE-POINTS, a line's each) nearest line
AT that tell a shape, two points at least: twice *SCAN-LINES-ABOUT* of
them, as many above as below where the page has them, the rest from the
other side."
  (let ((above '()) (below '()) (wanted (* 2 *scan-lines-about*)))
    (loop for i from (1- at) downto 0
          while (< (length above) wanted)
          when (>= (length (svref all i)) 2) do (push (svref all i) above))
    (loop for i from (1+ at) below (length all)
          while (< (length below) wanted)
          when (>= (length (svref all i)) 2) do (push (svref all i) below))
    (setf above (nreverse above) below (nreverse below))
    (let* ((up (min (length above) (max *scan-lines-about* (- wanted (length below)))))
           (down (min (length below) (- wanted up))))
      (append (subseq above 0 up) (subseq below 0 down)))))

(defun side-residual (word value mates about fallback)
  "How far WORD's VALUE (a function of a word) is from what MATES, words of
its line on one side of it, say it should be. For each mate and each of the
lines ABOUT it (LINE-POINTS each) that reaches both columns, take the
mate's value with the difference that line makes from the mate's column to
WORD's. So a line bowed, turned or seen at a slant as the lines about it
are sets no word apart. Where none reaches both, take the mate's value with
FALLBACK for each column between them. The middle of them, NIL for no
MATES."
  (when mates
    (let* ((x (word-centre word)) (n 0)
           (said (make-array (* (length mates) (max 1 (length about))) :element-type 'double-float)))
      (declare (dynamic-extent said) (type fixnum n) (type double-float x))
      (flet ((say (v)
               ;; kept in order as it is said, the least first
               (let ((v (float v 1d0)) (i n))
                 (declare (type fixnum i))
                 (loop while (and (plusp i) (> (aref said (1- i)) v))
                       do (setf (aref said i) (aref said (1- i))) (decf i))
                 (setf (aref said i) v)
                 (incf n))))
        (declare (inline say))
        (dolist (mate mates)
          (let ((from (word-centre mate)) (counted nil) (own (float (funcall value mate) 1d0)))
            (declare (type double-float from own))
            (dolist (points about)
              (let ((here (line-at points x)) (there (line-at points from)))
                (when (and here there)
                  (say (+ own (- (the double-float here) (the double-float there))))
                  (setf counted t))))
            (unless counted (say (+ own (* fallback (- x from))))))))
      (- (funcall value word) (aref said (floor n 2))))))

(defun line-residuals (word line value usable about fallback &optional without)
  "How far WORD's VALUE is from what the words of its LINE (a vector, from
left to right) say, as two values: from those on its left and from those on
its right (SIDE-RESIDUAL), *SCAN-NEIGHBOURS* of each that are USABLE, the
nearest first, WITHOUT left out; NIL for a side with none."
  (let ((at (position word line)) (left '()) (right '()))
    (loop for i from (1- at) downto 0
          for mate = (svref line i)
          while (< (length left) *scan-neighbours*)
          when (and (not (eq mate without)) (funcall usable mate)) do (push mate left))
    (loop for i from (1+ at) below (length line)
          for mate = (svref line i)
          while (< (length right) *scan-neighbours*)
          when (and (not (eq mate without)) (funcall usable mate)) do (push mate right))
    (values (side-residual word value (nreverse left) about fallback)
            (side-residual word value (nreverse right) about fallback))))

(defun both-sides (left right)
  "How far a word stands from its line, from LEFT and RIGHT, how far it
stands from what its words on each side say (NIL for a side with none): a
step away from both the same way, the smaller of them; NIL from both,
none; from one side alone, that one."
  (cond ((and left right) (if (plusp (* left right)) (if (< (abs left) (abs right)) left right) 0))
        (t (or left right))))

(defun turn-residual (word about tilt)
  "How far, in degrees, WORD is turned clockwise against its line: its
slope set beside TILT, the page's, and beside the slope the lines ABOUT it
\(LINE-POINTS of baselines) fall by across its columns, the middle of them,
where any reaches across it; turned against both the same way, the
smaller of the two, else 0. A line of a few words set at different
heights, as a form's label and value are, falls steeply between them,
where the page does not."
  (let ((x0 (word-box-x0 word)) (x1 (word-box-x1 word)) (slopes '()))
    (dolist (points about)
      (let ((a (line-at points x0)) (b (line-at points x1)))
        (when (and a b) (push (/ (- b a) (- x1 x0)) slopes))))
    (flet ((against (slope) (float (* (/ 180 pi) (atan (- (word-box-slope word) slope))))))
      (let ((page (against tilt)))
        (if slopes
            (let ((line (against (median-of slopes))))
              (cond ((not (plusp (* page line))) 0.0)
                    ((< (abs line) (abs page)) line)
                    (t page)))
            page)))))

(defparameter *scan-column-mates* 6
  "How many words over a word at the end of its line, and how many under
it, it is set beside, from twice as many lines either side (COLUMN-MATES).")

(defun column-mates (word lines at have)
  "Words in the lines LINES (from SCAN-LINES) above and below line AT that
stand over or under WORD, across half of the narrower of the two at least,
and are in HAVE (a table): *SCAN-COLUMN-MATES* above it and as many below
at most, from twice as many lines either side."
  (let ((most *scan-column-mates*))
    (let ((found '()) (taken 0))
      (declare (type fixnum taken))
      (flet ((across-p (other)
               (>= (* 2 (- (min (word-box-x1 other) (word-box-x1 word)) (max (word-box-x0 other) (word-box-x0 word))))
                   (min (- (word-box-x1 other) (word-box-x0 other)) (- (word-box-x1 word) (word-box-x0 word))))))
        (dolist (step '(-1 1) found)
          (setf taken 0)
          (loop for i = (+ at step) then (+ i step)
                repeat (* 2 most)
                while (and (< -1 i (length lines)) (< taken most))
                do (loop for o across (svref lines i)
                         while (< taken most)
                         when (and (gethash o have) (across-p o))
                           do (push o found) (incf taken))))))))

(defparameter *scan-widest-word* 5
  "How many times as wide as the page's words typically are a word may be
and still be judged (UNLIKE-WORDS): one wider is lines run together, a
rule or a mark across the page, not a word.")

(defparameter *scan-column-rows* 5
  "The fewest words one under another that make a column set apart
together (COLUMNS-UNLIKE).")

(declaim (inline middle-skipping))
(defun middle-skipping (sorted first second &optional (count (length sorted)) (even :upper))
  "The middle of the first COUNT of SORTED, a vector of numbers from the
least, as MEDIAN-OF finds it with EVEN (:upper, the upper of the two middle
ones of an even count, or :mean, halfway between them), the values at the
places FIRST and SECOND left out (either NIL for none): read by place,
nothing copied. NIL when nothing is left."
  (declare (type vector sorted) (type fixnum count))
  (let ((left (- count (if first 1 0) (if (and second (not (eql second first))) 1 0))))
    (when (plusp left)
      (let ((low (if (and first second) (min first second) (or first second)))
            (high (and first second (/= first second) (max first second))))
        ;; the Ath of those kept: each place left out at or before it moves it one on
        (flet ((kept (at)
                 (declare (type fixnum at))
                 (when (and low (<= low at)) (incf at))
                 (when (and high (<= high at)) (incf at))
                 (aref sorted at)))
          (if (and (eq even :mean) (evenp left))
              (/ (+ (kept (1- (floor left 2))) (kept (floor left 2))) 2)
              (kept (floor left 2))))))))

(defun middles-leaving-out (values)
  "For each of VALUES, a vector of numbers, the middle of the others as
MEDIAN-OF finds it with EVEN :mean (halfway between the two middle ones),
as a vector: the values sorted once, each one's left out by its place
\(MIDDLE-SKIPPING)."
  (let* ((n (length values))
         (order (sort (let ((v (make-array n))) (dotimes (i n v) (setf (svref v i) i))) #'<
                      :key (lambda (i) (elt values i))))
         (sorted (map 'vector (lambda (i) (elt values i)) order))
         (out (make-array n)))
    (dotimes (place n out)
      (setf (svref out (svref order place)) (middle-skipping sorted place nil n :mean)))))

(defun page-trend (lines value usable)
  "How far, by VALUE (a function of a word), the lines of LINES (from
SCAN-LINES) rise or fall together across the page, as a function of a
column. It is a curve of the second degree fitted to the words of lines of
five USABLE words or more (lines of text), each line's own height left
out. The words further from the middle of their line than three times as
far as words typically are (and than half a pixel) are left out, except where
nine lines in ten or more hold such words. The fit is by least squares. It
is then made again without the words more than three times as far from it
as the words typically are (and more than half a pixel), as words moved or
pasted are. It is 0 everywhere where there are no such lines. A page lying
bowed in a scanner, or seen at a slant, bends all its lines alike, and the
lines of text show it."
  (let* ((texts (loop for line across lines
                      for count = (count-if usable line)
                      when (>= count 5)
                        collect (let ((us (make-array count :element-type 'double-float))
                                      (ys (make-array count :element-type 'double-float))
                                      (k 0))
                                  (loop for w across line
                                        when (funcall usable w)
                                          do (setf (aref us k) (/ (word-centre w) 1000d0)
                                                   (aref ys k) (float (funcall value w) 1d0))
                                             (incf k))
                                  (cons us ys))))
         ;; a word further from the middle of its line than three times as far as words typically stand
         ;; from theirs, as a column moved or pasted in a table's row is, is left out from the first
         (texts (let* ((typical (median-of (loop for (nil . ys) in texts
                                                 append (let ((m (median-of (coerce ys 'list))))
                                                          (map 'list (lambda (y) (abs (- y m))) ys)))))
                       (bar (if typical (max 0.5d0 (* 3 typical)) 0d0))
                       ;; words far off their lines in nearly every line are the page's own shape, and kept
                       (bar (if (>= (count-if (lambda (text) (let ((m (median-of (coerce (cdr text) 'list))))
                                                                   (some (lambda (y) (> (abs (- y m)) bar))
                                                                         (cdr text))))
                                                  texts)
                                   (* 9/10 (length texts)))
                                most-positive-double-float
                                bar)))
                  (loop for (us . ys) in texts
                        for m = (median-of (coerce ys 'list))
                        for keep = (loop for y across ys collect (<= (abs (- y m)) bar))
                        for n = (count t keep)
                        when (>= n 3)
                          collect (let ((ku (make-array n :element-type 'double-float))
                                        (ky (make-array n :element-type 'double-float))
                                        (k 0))
                                    (loop for u across us for y across ys for kept in keep
                                          when kept do (setf (aref ku k) u (aref ky k) y) (incf k))
                                    (cons ku ky)))))
         (total (loop for (us) in texts sum (length us)))
         (off (make-array total :element-type 'double-float))
         (b 0d0) (c 0d0))
    (declare (type double-float b c) (type fixnum total))
    (labels ((away (us ys k)
               ;; how far word K of a line stands off the curve, the line's own middle by it left out
               (declare (type (simple-array double-float (*)) us ys) (type fixnum k))
               (let ((u (aref us k))) (- (aref ys k) (* b u) (* c u u))))
             (fit (bar)
               ;; the curve through the words no further off it than BAR, each line about its own middle;
               ;; how far each word stands off the curve it was fitted from, in OFF
               (declare (type double-float bar))
               (let ((xx 0d0) (xz 0d0) (zz 0d0) (xy 0d0) (zy 0d0) (at 0))
                 (declare (type double-float xx xz zz xy zy) (type fixnum at))
                 (loop for (us . ys) in texts
                       do (let* ((n (length us))
                                 (level (progn (dotimes (k n) (setf (aref off (+ at k)) (away us ys k)))
                                               ;; the line's middle by the curve so far
                                               (let ((scratch (make-array n :element-type 'double-float)))
                                                 (declare (dynamic-extent scratch))
                                                 (replace scratch off :start2 at)
                                                 (nth-least scratch n (floor n 2)))))
                                 (mu 0d0) (mz 0d0) (my 0d0) (m 0))
                            (declare (type double-float level mu mz my) (type fixnum n m)
                                     (type (simple-array double-float (*)) us ys))
                            (dotimes (k n)
                              (let ((d (- (aref off (+ at k)) level)))
                                (setf (aref off (+ at k)) (abs d))
                                (when (<= (abs d) bar)
                                  (let ((u (aref us k)))
                                    (incf mu u) (incf mz (* u u)) (incf my (aref ys k)) (incf m)))))
                            (when (>= m 3)
                              (setf mu (/ mu m) mz (/ mz m) my (/ my m))
                              (dotimes (k n)
                                (when (<= (aref off (+ at k)) bar)
                                  (let* ((u (aref us k)) (du (- u mu)) (dz (- (* u u) mz)) (dy (- (aref ys k) my)))
                                    (incf xx (* du du)) (incf xz (* du dz)) (incf zz (* dz dz))
                                    (incf xy (* du dy)) (incf zy (* dz dy))))))
                            (incf at n)))
                 (let ((det (- (* xx zz) (* xz xz))))
                   (when (> det 1d-12)
                     (setf b (/ (- (* xy zz) (* zy xz)) det)
                           c (/ (- (* zy xx) (* xy xz)) det)))))))
      (when (plusp total)
        (fit most-positive-double-float)
        ;; again, each word's distance from the first curve measured
        (fit most-positive-double-float)
        ;; again, the words far off the curve left out
        (fit (max 0.5d0 (* 3 (nth-least off total (floor total 2)))))))
    (lambda (x) (let ((u (/ x 1000d0))) (+ (* b u) (* c u u))))))

(defun columns-sharing-lines (columns)
  "COLUMNS, each a list of (LINE . WORD), its words one under another, with
every word left out that no word of another column stands beside in its
line, and then every column left with fewer than *SCAN-COLUMN-ROWS* words,
until none changes. Such a word's line cannot be told apart from its column
in the table COLUMNS-UNLIKE makes, and what it took for the word's offset
would be its own row on the page."
  (loop
    (let ((counts (make-hash-table)))
      (dolist (column columns)
        (dolist (cell column) (incf (gethash (car cell) counts 0))))
      (let ((kept (remove-if (lambda (column) (< (length column) *scan-column-rows*))
                             (mapcar (lambda (column)
                                       (remove-if (lambda (cell) (< (gethash (car cell) counts) 2)) column))
                                     columns))))
        (when (= (reduce #'+ kept :key #'length) (reduce #'+ columns :key #'length))
          (return kept))
        (setf columns kept)))))

(defun columns-unlike (lines value usable times least &optional trend)
  "The words of LINES (from SCAN-LINES) in columns set off their lines together,
each (WORD . HOW-FAR). Words one under another, *SCAN-COLUMN-ROWS* or more, in
lines of two USABLE words or more, make a column; the columns and lines of such
words are a table, of each word's VALUE (a function of a word: where it sits,
the page's tilt allowed for), the page's TREND at its place (PAGE-TREND, found
when not given) taken out. Each line's middle and each column's middle are taken
out of it in turn, twice, so that every column's own offset is told apart from
every line's, however many columns are moved. Words one under another in a
column, *SCAN-COLUMN-ROWS* or more, set off the same way by more than LEAST and
more than TIMES as far as words of lines of text typically stand from the middle
of theirs, alike within a third of their middle, are set off together. Columns
next to each other moved together each so. Runs set off opposite ways in the
same lines, as moving some columns of a table draws the others the other way,
are both given, EITHER true, as one of them moved. Not when every column of the
table is so: the page itself is turned or curled. Those words are given, each
\(WORD HOW-FAR EITHER)."
  (let* ((count (length lines)) (texts '())
         (trend (or trend (page-trend lines value usable)))
         ;; each word's value, the page's trend at its place taken out
         (level (lambda (w) (- (funcall value w) (funcall trend (word-centre w)))))
         (columns '()) (out '()))
    ;; how far the words of lines of text stand from the middle of their lines, which a column moved in
    ;; a table's row does not shift
    (loop for line across lines
          for others = (remove-if-not usable line)
          when (>= (length others) 5)
            do (let ((m (median-of (map 'list level others))))
                 (loop for w across others do (push (abs (- (funcall level w) m)) texts))))
    (flet ((over-p (a b)
             (>= (- (min (word-box-x1 a) (word-box-x1 b)) (max (word-box-x0 a) (word-box-x0 b)))
                 (* 1/2 (min (- (word-box-x1 a) (word-box-x0 a)) (- (word-box-x1 b) (word-box-x0 b))))))
           (row-p (line) (>= (count-if usable line) 2)))
      ;; the columns: words one under another in lines of two words or more, a word of each line at most
      (let ((taken (make-hash-table :test 'eq)))
        (loop for at below count
              when (row-p (svref lines at))
                do (loop for word across (svref lines at)
                         when (and (funcall usable word) (not (gethash word taken)))
                           do (let ((column (list (cons at word))))
                                (loop for i from (1+ at) below count
                                      for below = (and (row-p (svref lines i))
                                                       (find-if (lambda (o)
                                                                  (and (funcall usable o)
                                                                       (not (gethash o taken))
                                                                       (over-p word o)))
                                                                (svref lines i)))
                                      when below do (push (cons i below) column))
                                (dolist (c column) (setf (gethash (cdr c) taken) t))
                                (when (>= (length column) *scan-column-rows*) (push (nreverse column) columns))))))
      (setf columns (columns-sharing-lines columns))
      (when (cdr columns)
        (let* ((columns (coerce (sort columns #'< :key (lambda (c) (word-centre (cdr (first c))))) 'simple-vector))
               (n (length columns))
               ;; the table: each column's words by line, their values, less the line's and the column's middles
               (cells (make-hash-table :test 'eq))
               (row-of (make-hash-table))
               (column-offset (make-array n :initial-element 0)))
          (loop for c across columns
                do (loop for (at . w) in c do (setf (gethash w cells) (funcall level w)) (push w (gethash at row-of))))
          (dotimes (pass 2)
            (loop for words being the hash-values of row-of
                  do (when (cdr words)
                       (let ((m (median-of (mapcar (lambda (w) (gethash w cells)) words) :even :mean)))
                         (dolist (w words) (decf (gethash w cells) m)))))
            (loop for c across columns for k from 0
                  do (let ((m (median-of (mapcar (lambda (cell) (gethash (cdr cell) cells)) c) :even :mean)))
                       (incf (aref column-offset k) m)
                       (dolist (cell c) (decf (gethash (cdr cell) cells) m)))))
          (let* ((spread (if texts (median-of texts :even :mean) 0))
                 (runs (make-array n :initial-element nil)))
            ;; in each column, the runs of words one under another set off the same way, by more than the least
            ;; and the multiple of the lines of text, and set off alike, within a third of their middle
            (dotimes (k n)
              (let* ((c (svref columns k))
                     (offsets (mapcar (lambda (cell) (+ (aref column-offset k) (gethash (cdr cell) cells))) c))
                     (run '()))
                (flet ((close-run ()
                         (when (>= (length run) *scan-column-rows*)
                           (let* ((ds (mapcar #'cdr run)) (middle (median-of ds :even :mean)))
                             (when (<= (median-of (mapcar (lambda (d) (abs (- d middle))) ds)
                                                  :even :mean) (/ (abs middle) 3))
                               (push run (aref runs k)))))
                         (setf run '())))
                  (loop for cell in c for d in offsets
                        do (if (and (> (abs d) least) (> (abs d) (* times spread))
                                    (or (null run) (plusp (* d (cdr (first run))))))
                               (push (cons (cdr cell) d) run)
                               (progn (close-run)
                                      (when (and (> (abs d) least) (> (abs d) (* times spread)))
                                        (push (cons (cdr cell) d) run)))))
                  (close-run))))
            ;; every column of the table set off the same way: the page, not a column
            (unless (let ((signs (loop for k below n
                                       collect (and (aref runs k) (signum (cdr (first (first (aref runs k)))))))))
                      (and (every #'identity signs) (every (lambda (s) (= s (first signs))) signs)))
              ;; columns moved in the lines of a table draw the others of those lines the other way: runs set off
              ;; opposite ways in the same lines are named both, one of them moved
              (let ((line-of (make-hash-table :test 'eq)))
                (loop for at below count do (loop for w across (svref lines at) do (setf (gethash w line-of) at)))
                (dotimes (k n)
                  (dolist (run (aref runs k))
                    (let* ((sign (signum (cdr (first run)))) (rows (mapcar (lambda (p) (gethash (car p) line-of)) run))
                           (either (loop for j below n
                                         thereis (and (/= j k)
                                                      (some (lambda (other)
                                                              (and (/= (signum (cdr (first other))) sign)
                                                                   (intersection rows
                                                                                 (mapcar (lambda (p)
                                                                                           (gethash (car p) line-of))
                                                                                           other))))
                                                            (aref runs j))))))
                      (loop for (word . d) in run do (push (list word d either) out))))))))))
      out)))

(defparameter *scan-region-lines* 6
  "The most lines a region of words set apart together may span
\(REGIONS-UNLIKE).")

(defun regions-unlike (lines measure bar &optional (aside (constantly nil)))
  "The blocks of words of LINES (from SCAN-LINES) set apart together by MEASURE
\(a function of a word, how it looks), each a list of (WORD . HOW-FAR), a word
in one block at most. A block is a number of lines next to each other,
*SCAN-REGION-LINES* at most, over the same columns, whose words all stand apart
the same way, by more than BAR. They stand apart both from the words over the
block (in the three lines above it) and from those under it (in the three lines
below). Each of those is set beside the words over or under it, the block itself
left out. At the foot of the page, or over or under a blank gap three lines
tall, it is judged from the side that has lines alone. A block at the top of the
page, where headings and forms stand apart honestly, is not judged so. Four
words at least; a block of one line three quarters of it at least, or the rest
of the line no further from the lines about it than half of BAR. Words ASIDE
says (a function of a word) are no words over or under a block for others, as
the words of a band of paper set apart are not (PAPER-BANDS). A page darkening
or lightening down its length stands apart from the lines on one side one way
and from those on the other the other way, and is not so."
  (let* ((out '()) (count (length lines)) (taken (make-hash-table :test 'eq)) (values (make-hash-table :test 'eq))
         ;; what BESIDE gave for each word and the first line it looked at; the ways of the words of each line
         ;; of the block from the top being tried to each bottom
         (besides (make-hash-table :test 'eq)) (ways-of (make-hash-table))
         (tops (map 'vector (lambda (line) (word-box-y0 (svref line 0))) lines))
         (pitch (if (> count 1)
                    (median-of (loop for i from 1 below count collect (- (aref tops i) (aref tops (1- i)))))
                    0)))
    (labels ((value (word)
               ;; MEASURE of WORD, taken once
               (or (gethash word values) (setf (gethash word values) (funcall measure word))))
             (over-p (a b) (and (< (word-box-x0 b) (word-box-x1 a)) (> (word-box-x1 b) (word-box-x0 a))))
             (open-p (from to)
               ;; no lines of the page from FROM to TO: the top or the foot of the page, or a blank gap
               (or (< to 0) (>= from count)
                   (> (abs (- (aref tops (max 0 (min (1- count) to))) (aref tops (max 0 (min (1- count) from)))))
                      (* 3 pitch))))
             (beside (word from to)
               ;; the middle of the words over or under WORD in lines FROM to TO (always three), NIL for none
               (let ((known (assoc from (gethash word besides))))
                 (if known
                     (cdr known)
                     (let ((middle (beside-anew word from to)))
                       (push (cons from middle) (gethash word besides))
                       middle))))
             (beside-anew (word from to)
               (let ((n (loop for i from (max 0 from) to (min (1- count) to)
                              sum (count-if (lambda (o) (and (over-p word o) (not (funcall aside o))))
                                            (svref lines i)))))
                 (declare (type fixnum n))
                 (when (plusp n)
                   (let ((found (make-array n)) (k 0))
                     (declare (dynamic-extent found) (type fixnum k))
                     (loop for i from (max 0 from) to (min (1- count) to)
                           do (loop for o across (svref lines i)
                                    when (and (over-p word o) (not (funcall aside o)))
                                      do (setf (svref found k) (value o)) (incf k)))
                     (nth-least found n (floor n 2))))))
             (apart (word top bottom)
               ;; how far WORD stands from the words over the block from TOP to BOTTOM and under it, both
               ;; the same way: the nearer of the two; where the page has no lines on one side, from the
               ;; other alone
               (let* ((v (value word))
                      (up (let ((m (beside word (- top 3) (1- top)))) (and m (- v m))))
                      (down (let ((m (beside word (1+ bottom) (+ bottom 3)))) (and m (- v m)))))
                 (cond ((and up down) (and (plusp (* up down)) (if (< (abs up) (abs down)) up down)))
                       ((and up (or (= bottom (1- count)) (open-p bottom (1+ bottom)))) up)
                       ((and down (plusp top) (open-p (1- top) top)) down))))
             (plain-p (word top bottom near)
               ;; WORD no further than NEAR from the words over the block from TOP to BOTTOM, nor from
               ;; those under it, with one side at least to tell
               (let* ((v (value word))
                      (up (beside word (- top 3) (1- top)))
                      (down (beside word (1+ bottom) (+ bottom 3))))
                 (and (or up down)
                      (or (null up) (<= (abs (- v up)) near))
                      (or (null down) (<= (abs (- v down)) near))))))
      (loop for top below count
            do (clrhash ways-of)
               (loop for word across (svref lines top)
                     ;; the top of a block: unlike the words over it, or none over it
                     do (let ((up (let ((m (beside word (- top 3) (1- top)))) (and m (- (value word) m)))))
                          (when (if up (> (abs up) bar) (and (plusp top) (open-p (1- top) top)))
                            (loop for bottom from top below (min count (+ top *scan-region-lines*))
                                  do (let* ((sign nil) (block '()) (whole t))
                                       ;; in each line of the block, the run of words next to each other set
                                       ;; apart the same way that reaches over WORD
                                       (loop for i from top to bottom while whole
                                             do (let* ((line (svref lines i))
                                                       (ways (let ((key (+ (* i count) bottom)))
                                                               (or (gethash key ways-of)
                                                                   (setf (gethash key ways-of)
                                                                         (map 'vector (lambda (o) (apart o top bottom))
                                                                              line)))))
                                                       (at (position-if (lambda (o) (over-p word o)) line)))
                                                  (flet ((good (k) (let ((d (svref ways k)))
                                                                     (and d
                                                                          (> (abs d) bar)
                                                                          (or (null sign) (= (signum d) sign))))))
                                                    (if (and at (good at))
                                                        (progn
                                                          (setf sign (signum (svref ways at)))
                                                          (let ((from at) (to at))
                                                            (loop while (and (plusp from) (good (1- from)))
                                                                  do (decf from))
                                                            (loop while (and (< (1+ to) (length line)) (good (1+ to)))
                                                                  do (incf to))
                                                            (loop for k from from to to
                                                                  do (push (cons (svref line k) (svref ways k))
                                                                           block))))
                                                        (setf whole nil)))))
                                       (when (and whole (>= (length block) 4)
                                                  ;; a block of one line is the whole line, near enough, or the rest
                                                  ;; of the line is like the lines about it
                                                  (or (< top bottom)
                                                      (>= (* 4 (length block)) (* 3 (length (svref lines top))))
                                                      (loop for o across (svref lines top)
                                                            always (or (assoc o block)
                                                                       (plain-p o top bottom (/ bar 2)))))
                                                  ;; a side to judge it by
                                                  (or (beside word (- top 3) (1- top))
                                                      (beside word (1+ bottom) (+ bottom 3))))
                                         (let ((new (remove-if (lambda (pair) (gethash (car pair) taken)) block)))
                                           (when new
                                             (dolist (pair new) (setf (gethash (car pair) taken) t))
                                             (push (nreverse new) out))))))))))
      (nreverse out))))

(defun bow-p (bend from to)
  "True when BEND (a function of a column, PAGE-TREND) across the columns
FROM to TO is a bow, however deep: its ends standing apart by no more than
twice how far it strays from the straight line between them, read at ten
steps. A bend that mostly turns the lines is the page's tilt misread, as
a photograph taken at a slant to the page shows."
  (let* ((a (funcall bend from)) (b (funcall bend to))
         (sag (loop for k from 1 below 10
                    for x = (+ from (* k 1/10 (- to from)))
                    maximize (abs (- (funcall bend x) (+ a (* k 1/10 (- b a))))))))
    (<= (abs (- b a)) (* 2 sag))))

(defparameter *scan-bow-lines* 6
  "The fewest lines of text that tell a page's bow is shared by all its
lines (UNLIKE-WORDS).")

(defun flat-page-p (lines tilt &optional (bend (constantly 0)) (fewest 1))
  "True when the lines of LINES (from SCAN-LINES) keep straight as a flat page's
do. Take each line of five words or more, a line of text rather than a table's
row, a column of which may be moved. Take how far its words' baselines stand
from the middle of the others, the page's TILT and its BEND allowed for (a
function of a column, what all its lines rise or fall by there, PAGE-TREND), the
lower middle of them. The middle of those over the page is a third of a pixel at
most. Where FEWEST lines at least are asked for, as to tell a bend all the lines
share, it is over that many, and three quarters of them half a pixel at most.
Where FEWEST is one and words typically stand a third of a pixel or less from
the middle of their lines, as on a scanner's glass, a word standing further from
the middle of its line than three times that (and than half a pixel) is left out
of its line. A column moved or pasted in a table's row does so. Leaving it out
means that what is changed does not hide itself, but where nine lines in ten or
more hold such words. Then a bend, a page photographed, or one whose every line
droops at its end, is told from all the words. A page lying in a scanner bowed
bends all its lines alike, and the bend taken out leaves them straight; a page
photographed curls and slants each of its lines its own way."
  (let* ((rows (loop for line across lines
                     for others = (remove-if #'word-box-cut line)
                     when (>= (length others) 5)
                       collect (map 'vector
                                    (lambda (o)
                                      (- (word-box-baseline o) (* tilt (word-centre o)) (funcall bend (word-centre o))))
                                    others)))
         ;; how far words typically stand from the middle of their lines; a word further than three times
         ;; that, as a column moved or pasted in a table's row is, is left out of its line
         (typical (median-of (loop for at in rows
                                   append (let ((m (median-of (coerce at 'list))))
                                            (map 'list (lambda (v) (abs (- v m))) at)))))
         (bar (and typical (max 1/2 (* 3 typical))))
         ;; words far off their lines in nearly every line are the page's own shape, not a column changed
         (few (and bar (< (count-if (lambda (at) (let ((m (median-of (coerce at 'list))))
                                                        (some (lambda (v) (> (abs (- v m)) bar)) at)))
                                          rows)
                           (* 9/10 (length rows)))))
         (straight (loop for at in rows
                         for m = (median-of (coerce at 'list))
                         for kept = (if (and (= fewest 1) (<= typical 1/3) few)
                                        (remove-if (lambda (v) (> (abs (- v m)) bar)) at)
                                        at)
                         when (>= (length kept) 3)
                           collect (let ((ds (sort (map 'list
                                                        (lambda (v m) (abs (- v m)))
                                                        kept
                                                        (middles-leaving-out kept)) #'<)))
                                     (nth (floor (1- (length ds)) 2) ds)))))
    (and straight (>= (length straight) fewest)
         (let ((sorted (sort straight #'<)))
           (and (<= (nth (floor (length sorted) 2) sorted) 1/3)
                (or (= fewest 1) (<= (nth (floor (* 3 (length sorted)) 4) sorted) 1/2)))))))

(defun light-trend (words)
  "How the light falls across the page of WORDS (WORD-BOXes), as a function of a
column and a row, the grey of their paper there. It is a smooth surface of the
second degree fitted to each word's paper at its middle by least squares, three
times. Each time it is fitted without the words more than three times as far
from the surface so far as the words typically are (and more than a grey level
and a half), the first time from the middle paper. Words pasted on paper of
their own, or a band printed again, are left out. A lamp or a window lights a
page unevenly but smoothly; a scanner nearly evenly."
  (let* ((n (length words))
         (xs (make-array n :element-type 'double-float)) (ys (make-array n :element-type 'double-float))
         (zs (make-array n :element-type 'double-float)) (offs (make-array n :element-type 'double-float))
         (keep (make-array n :element-type 'bit :initial-element 1))
         (c (make-array 6 :element-type 'double-float :initial-element 0d0))
         (a (make-array '(6 7) :element-type 'double-float))
         (terms (make-array 6 :element-type 'double-float)))
    (declare (type fixnum n))
    (loop for w in words for k from 0
          do (setf (aref xs k) (/ (word-centre w) 1000d0)
                   (aref ys k) (/ (+ (word-box-y0 w) (word-box-y1 w)) 2000d0)
                   (aref zs k) (float (word-box-paper w) 1d0)))
    (labels ((at (x y)
               (declare (type double-float x y))
               (+ (aref c 0) (* (aref c 1) x) (* (aref c 2) y) (* (aref c 3) x x) (* (aref c 4) x y)
                  (* (aref c 5) y y)))
             (fit ()
               ;; the normal equations of the kept points, solved by elimination
               (fill (make-array 42 :element-type 'double-float :displaced-to a) 0d0)
               (dotimes (k n)
                 (when (= 1 (aref keep k))
                   (let ((x (aref xs k)) (y (aref ys k)))
                     (setf (aref terms 0) 1d0 (aref terms 1) x (aref terms 2) y
                           (aref terms 3) (* x x) (aref terms 4) (* x y) (aref terms 5) (* y y))
                     (dotimes (i 6)
                       (dotimes (j 6) (incf (aref a i j) (* (aref terms i) (aref terms j))))
                       (incf (aref a i 6) (* (aref terms i) (aref zs k)))))))
               (dotimes (i 6)
                 (let ((pivot i))
                   (loop for r from i below 6 when (> (abs (aref a r i)) (abs (aref a pivot i))) do (setf pivot r))
                   (when (< (abs (aref a pivot i)) 1d-9) (return-from fit nil))
                   (dotimes (j 7) (rotatef (aref a i j) (aref a pivot j)))
                   (dotimes (r 6)
                     (unless (= r i)
                       (let ((f (/ (aref a r i) (aref a i i))))
                         (dotimes (j 7) (decf (aref a r j) (* f (aref a i j)))))))))
               (dotimes (i 6) (setf (aref c i) (/ (aref a i 6) (aref a i i))))
               t))
      (let ((middle (if words (float (median-of (mapcar #'word-box-paper words)) 1d0) 0d0)))
        (setf (aref c 0) middle)
        (when (>= n 12)
          ;; from the middle paper, three times: the words near enough the surface so far fitted
          (dotimes (pass 3)
            (dotimes (k n) (setf (aref offs k) (abs (- (aref zs k) (at (aref xs k) (aref ys k))))))
            (let ((bar (max 1.5d0
                            (* 3 (nth-least (replace (make-array n :element-type 'double-float) offs) n (floor n 2)))))
                  (was (copy-seq c)))
              (dotimes (k n) (setf (aref keep k) (if (<= (aref offs k) bar) 1 0)))
              (unless (fit) (replace c was) (return)))))
        (lambda (x y) (at (/ (float x 1d0) 1000d0) (/ (float y 1d0) 1000d0)))))))

(defun even-light-p (words light)
  "True when the paper of WORDS (WORD-BOXes) is lit evenly once the smooth
fall of the light across the page, LIGHT (LIGHT-TREND), is taken out: the
middle of how far each word's paper stands from it two grey levels at
most. A photograph's light falls unevenly beyond a smooth trend, where
the paper curls or a shadow falls, by six grey levels and more."
  (and words
       (<= (median-of (mapcar (lambda (w) (abs (- (word-box-paper w)
                                                   (funcall light
                                                            (word-centre w)
                                                            (/ (+ (word-box-y0 w) (word-box-y1 w)) 2)))))
                              words))
           2)))

;;; Bands of paper set apart

(defstruct (paper-band (:copier nil) (:predicate nil))
  "A band of a scanned picture's rows whose paper stands apart from the
paper above and below it (PAPER-BANDS). TOP and BOTTOM are its rows in
the picture made level (the last excluded), X0 and X1 the columns of the
text it crosses. PAPER is the grey of its blank paper, ABOVE that of the
blank paper within a line above it and BELOW within a line below it.
WORDS is how many of the page's words read it holds, LINES how many lines
of text its rows span."
  top bottom x0 x1 paper above below (words 0) (lines 0))

(defparameter *band-least* 6
  "The fewest grey levels the paper of a band of rows must stand apart
from the paper above and below it to be named (PAPER-BANDS).")

(defun row-papers (grey width height slope x0 x1 top rows)
  "Three vectors of ROWS fixnums, for each row of the picture GREY (WIDTH
by HEIGHT) from TOP, followed along SLOPE (how far the lines fall for
each pixel across) over the columns X0 below X1. The first is its paper,
the middle of the grey levels *BAND-PAPER-SHARE* of the pixels of each
fifth of it reach or stay under, so that a patch across less than half
the row moves it not. The second is its ink, the darkest fiftieth of it.
The third is its lightest hundredth."
  (declare (type grey-pixels grey) (type fixnum width height x0 x1 top rows))
  (let ((paper (make-array rows :element-type 'fixnum))
        (dark (make-array rows :element-type 'fixnum))
        (light (make-array rows :element-type 'fixnum))
        (counts (make-array 256 :element-type 'fixnum))
        (part (make-array 256 :element-type 'fixnum))
        (fifths (make-array 5 :element-type 'fixnum))
        ;; how far each column's rows fall, worked out once
        (fall (let ((fall (make-array (- x1 x0) :element-type 'fixnum)))
                (dotimes (i (- x1 x0) fall) (setf (aref fall i) (round (* slope (+ x0 i))))))))
    (dotimes (r rows (values paper dark light))
      (fill counts 0)
      (let ((n 0))
        (declare (type fixnum n))
        (dotimes (k 5)
          (fill part 0)
          (let ((in 0))
            (declare (type fixnum in))
            (loop for x from (+ x0 (floor (* k (- x1 x0)) 5)) below (+ x0 (floor (* (1+ k) (- x1 x0)) 5))
                  for y of-type fixnum = (+ top r (aref fall (- x x0)))
                  when (< -1 y height)
                    do (let ((g (aref grey (+ (* y width) x))))
                         (incf (aref part g)) (incf (aref counts g)) (incf in)))
            (incf n in)
            (setf (aref fifths k) (counted-level part (max 1 (ceiling (* *band-paper-share* in)))))))
        (flet ((at (share) (counted-level counts (max 1 (ceiling (* share n))))))
          (setf (aref paper r) (median-of (coerce fifths 'list))
                (aref dark r) (at 1/50)
                (aref light r) (at 99/100)))))))

(defun rows-away (paper blank reach)
  "How far the paper of each row (PAPER, a vector of fixnums) stands from
the middle of the rows of its kind within REACH rows of it, a vector as
long: a row of blank paper (its bit in BLANK 1) beside such rows, a row
crossing letters beside such rows. A window of them is counted as it
slides down the page."
  (declare (type (simple-array fixnum (*)) paper) (type simple-bit-vector blank) (type fixnum reach))
  (let* ((rows (length paper))
         (away (make-array rows :element-type 'fixnum))
         (counts (make-array 256 :element-type 'fixnum)))
    (dolist (kind '(0 1) away)
      (fill counts 0)
      (let ((in 0) (from 0) (to 0))
        (declare (type fixnum in from to))
        (dotimes (r rows)
          (loop while (< to (min rows (+ r reach 1)))
                do (when (= kind (sbit blank to))
                     (incf (aref counts (aref paper to)))
                     (incf in))
                   (incf to))
          (loop while (< from (- r reach))
                do (when (= kind (sbit blank from))
                     (decf (aref counts (aref paper from)))
                     (decf in))
                   (incf from))
          (when (= kind (sbit blank r))
            (setf (aref away r) (- (aref paper r) (counted-level counts (ceiling in 2))))))))))

(defun paper-bands (grey width height tilt words)
  "The bands of rows of the scanned picture GREY (WIDTH by HEIGHT, its
lines falling TILT for each pixel across) whose paper stands apart from
the paper above and below them, as PAPER-BANDs, from WORDS, its words
\(WORD-BOXes), which tell where its text is. Each row's paper is read
across the columns the text spans, followed along the page's tilt
\(ROW-PAPERS). It is set beside the middle of the rows of its kind about
it, as far as seven lines either way (ROWS-AWAY). A band is a run of rows
standing apart the same way, from one line of text tall to
*SCAN-REGION-LINES* lines. It stands apart by more than four times as far
as the page's rows typically stray and by *BAND-LEAST* grey levels at
least. Its own paper is read in its rows of blank paper, between its lines
or about them, which a hatching or a bar across a line has none of. The
blank paper within a line above it, and that within a line below it, each
stand the other way from it by *BAND-LEAST* at least: a step or a slope of
the light, or a tinted panel closed by a rule, is on one side only. Its
edges are sharp. A quarter of a line's height at most of the blank rows
within a line of each edge stand between a quarter and three quarters of
the way towards it, as no shadow, curl of the paper or fall of the light
leaves them. It has ink in it, as dark beside its paper as half the page's
ink is beside the page's, so that a box of one grey is not one and thin
light type scanned at 200 dots an inch is. And, on darker paper, it has no
marks lighter than halfway back to the paper about it, as type set in
reverse, light on a dark bar, has. Only on a page whose light is even once
its smooth fall is taken out (LIGHT-TREND, EVEN-LIGHT-P), as for the
blocks of words of REGIONS-UNLIKE. Runs of one band its noise parted, a
line apart at most, are one, judged whole. However much darker or lighter
the band is, so long as ink still shows in it, it is found: its words need
not be read, and those of a darker band are read again with its paper
lifted to the page's (BANDS-LIFTED). A band of ink alone printed darker on
the page's own paper is not one."
  (declare (type grey-pixels grey) (type fixnum width height))
  (let* ((text (remove-if #'word-box-lone words))
         (tall (and text (median-of (mapcar (lambda (w) (- (word-box-y1 w) (word-box-y0 w))) text))))
         (tops (and text (sort (remove-duplicates (mapcar #'word-box-y0 text)) #'<)))
         (pitch (if (cdr tops) (median-of (loop for (a b) on tops while b collect (- b a))) tall)))
    (when (and text (cddr tops) (>= tall 6) (even-light-p text (light-trend text)))
      (let* ((x0 (reduce #'min text :key #'word-box-x0)) (x1 (reduce #'max text :key #'word-box-x1))
             (top (reduce #'min text :key #'word-box-y0)) (bottom (reduce #'max text :key #'word-box-y1))
             (rows (- bottom top)) (ramp (max 2 (floor tall 4))) (out '()))
        (multiple-value-bind (paper dark light)
            (row-papers grey width height (if (< (abs tilt) 0.0003) 0 tilt) x0 x1 top rows)
          ;; a row of blank paper between lines, or one crossing letters, whose paper reads a little darker for
          ;; the ink about it
          (let* ((blank (let ((bits (make-array rows :element-type 'bit)))
                          (dotimes (r rows bits)
                            (setf (sbit bits r) (if (>= (* 4 (aref dark r)) (* 3 (aref paper r))) 1 0)))))
                 (away (rows-away paper blank (* 7 pitch)))
                 (bar (max *band-least* (* 4 (median-of (map 'list #'abs away)))))
                 ;; how dark the page's ink is beside its paper, in the rows crossing letters
                 (inked (median-of (loop for k below rows when (zerop (sbit blank k))
                                         collect (/ (aref dark k) (max 1 (aref paper k))))))
                 (r 0))
            (labels ((apart-p (k sign) (and (> (abs (aref away k)) bar) (= (signum (aref away k)) sign)))
                     (over (from to key) (loop for k from (max 0 from) below (min rows to) collect (aref key k)))
                     (sharp-p (from to d)
                       ;; few rows of blank paper near an edge stand part of the way towards the band's, the
                       ;; ringing a JPEG leaves the other way beside an edge not counted
                       (<= (loop for k from (max 0 from) below (min rows to)
                                 count (and (= 1 (sbit blank k))
                                            (< (/ (abs d) 4) (* (signum d) (aref away k)) (* 3/4 (abs d)))))
                           ramp))
                     (side (from to)
                       ;; the middle paper of the blank rows from FROM below TO, NIL for none
                       (median-of (loop for k from (max 0 from) below (min rows to)
                                        when (= 1 (sbit blank k)) collect (aref paper k))))
                     (band-p (r end d own above below)
                       (and (>= (- end r) tall) (<= (- end r) (* *scan-region-lines* pitch)) (> (abs d) bar)
                            ;; blank paper within a line above it and within a line below, each standing the
                            ;; other way from it by the least at least: no step or slope of the light, which
                            ;; is on one side alone
                            above below
                            (>= (* (signum d) (- own above)) *band-least*)
                            (>= (* (signum d) (- own below)) *band-least*)
                            (sharp-p (- r tall) (+ r tall) d) (sharp-p (- end tall) (+ end tall) d)
                            ;; ink in it, as dark beside its paper as half the page's is at least, and on darker
                            ;; paper no marks lighter than it, as type set in reverse, light on a dark bar, has
                            (let ((own-ink (median-of (loop for k from r below end when (zerop (sbit blank k))
                                                            collect (/ (aref dark k) own)))))
                              (and own-ink inked (< own-ink (/ (+ 1 inked) 2))))
                            (or (plusp d) (<= (median-of (over r end light)) (- own (/ d 2)))))))
              (loop while (< r rows)
                    do (if (<= (abs (aref away r)) bar)
                           (incf r)
                           (let ((end r) (sign (signum (aref away r))))
                             ;; the run, across rows nearer the paper about it, a line of them at most, as a row
                             ;; of heavy ink or the band's own noise makes: its runs so parted are one band,
                             ;; judged whole
                             (loop while (and (< end rows) (apart-p end sign))
                                   do (incf end)
                                      (let ((next (loop for k from end below (min rows (+ end pitch 1))
                                                        when (apart-p k sign) return k)))
                                        (when next (setf end next))))
                             (let ((d (median-of (over r end away)))
                                   (own (median-of (loop for k from r below end
                                                         when (= 1 (sbit blank k)) collect (aref paper k)))))
                               ;; blank paper between its lines or about them, as a hatching or a bar has none
                               (let ((above (side (- r pitch) (- r ramp))) (below (side (+ end ramp) (+ end pitch))))
                                 (when (and own (plusp own) (band-p r end d own above below))
                                   (push (make-paper-band :top (+ top r) :bottom (+ top end) :x0 x0 :x1 x1
                                                          :paper own :above above :below below
                                                          :words (count-if
                                                                  (lambda (w)
                                                                    (<= (+ top r)
                                                                        (* 1/2 (+ (word-box-y0 w) (word-box-y1 w)))
                                                                        (+ top end)))
                                                                  text)
                                                          :lines (max 1 (round (- end r) pitch)))
                                         out))))
                             (setf r end)))))))
        (nreverse out)))))

(deftype doubles () "A simple vector of double-floats." '(simple-array double-float (*)))

(deftype fixnums () "A simple vector of fixnums." '(simple-array fixnum (*)))

(defstruct (unlike-reading (:constructor %make-unlike-reading) (:copier nil) (:predicate nil))
  "One reading of a page's words by WORDS-UNLIKE: its LINES (from SCAN-LINES)
falling TILT for each pixel across, the words KEPT to set beside others, FLAT,
BEND, LIGHT and ASIDE as WORDS-UNLIKE takes them. OUT, the words found
unlike the rest so far, each (WORD WAY...) the latest first; INKED, the
blocks set apart by their ink alone, kept until the others are known.
MIDDLE, the paper's middle light, FACTORS each word's light by it, WIDEST
the widest a word set beside others may be. The rest is scratch, made once:
OTHERS, ORDER, PLACES, VALUES, SORTED, MIDDLES and SCRATCH for one line's
words, as long as the longest line; SIDES and FARS for every word's
distances; and the tables of each measure (NEAR, TWO-SIDED, FAR, LINE-NEAR,
LINE-FAR). ROWS is each word alone on its line with the words of its row
\(WORD-ROWS), made by the first look read; ROW-WAYS, the looks each such
word stands apart from its row by, each (PASS . OFF) (ROWS-UNLIKE)."
  lines tilt kept flat bend light aside (out '()) (inked '()) middle (factors (make-hash-table :test 'eq)) widest
  rows (row-ways (make-hash-table :test 'eq))
  (others #() :type simple-vector) (order (make-array 0 :element-type 'fixnum) :type fixnums)
  (places (make-array 0 :element-type 'fixnum) :type fixnums)
  (values (make-array 0 :element-type 'double-float) :type doubles)
  (sorted (make-array 0 :element-type 'double-float) :type doubles)
  (middles (make-array 0 :element-type 'double-float) :type doubles)
  (scratch (make-array 0 :element-type 'double-float) :type doubles)
  (sides (make-array 0 :element-type 'double-float) :type doubles)
  (fars (make-array 0 :element-type 'double-float) :type doubles)
  (near (make-hash-table :test 'eq)) (two-sided (make-hash-table :test 'eq)) (far (make-hash-table :test 'eq))
  (line-near (make-hash-table :test 'eq)) (line-far (make-hash-table :test 'eq)))

(defun make-unlike-reading (lines tilt kept flat light bend aside)
  "A new UNLIKE-READING of LINES, its scratch as long as the longest line and
the page's words."
  (let ((longest (reduce #'max lines :key #'length :initial-value 0))
        (count (loop for line across lines sum (length line))))
    (flet ((doubles (n) (make-array n :element-type 'double-float))
           (fixnums (n) (make-array n :element-type 'fixnum)))
      (%make-unlike-reading
       :lines lines :tilt tilt :kept kept :flat flat :bend bend :light light :aside aside
       :middle (and light (median-of (loop for line across lines append (map 'list #'word-box-paper line))))
       :widest (* *scan-widest-word*
                  (median-of (loop for line across lines
                                   append (loop for w across line collect (- (word-box-x1 w) (word-box-x0 w))))))
       :others (make-array longest) :order (fixnums longest) :places (fixnums longest)
       :values (doubles longest) :sorted (doubles longest) :middles (doubles longest) :scratch (doubles longest)
       :sides (doubles (* 2 count)) :fars (doubles count)))))

(defun unlike-lit (reading w v)
  "V, a value of the word W, as it would be under READING's page's middle
light."
  (let ((factors (unlike-reading-factors reading)))
    (* v (or (gethash w factors)
             (setf (gethash w factors)
                   (let ((here (funcall (unlike-reading-light reading)
                                        (word-centre w) (/ (+ (word-box-y0 w) (word-box-y1 w)) 2))))
                     (if (plusp here) (/ (unlike-reading-middle reading) here) 1d0)))))))

(defstruct (unlike-pass (:constructor %make-unlike-pass) (:copier nil) (:predicate nil))
  "One measure of *SCAN-MEASURES* read over the words of an UNLIKE-READING:
its KEY, MEASURE (a function of a word), LEAST, TIMES, FEWER and MORE as
that table gives them. SITS, true for where a word sits (:offset, :turn);
VALUE, what is set beside the line's shape; USABLE, the words set beside
others; JUDGED, those that may be named; FALLBACK, a line's slope where its
shape cannot be told; POINTS, each line's LINE-POINTS; STRAIGHTNESS, how
straight and even each line keeps. N-SIDES and N-FARS count the distances
kept in the reading's SIDES and FARS; BETWEEN, the measure of the words
with neighbours on both sides."
  key measure least times fewer more sits value usable judged fallback points straightness
  (n-sides 0 :type fixnum) (n-fars 0 :type fixnum) (between '()))

(defun make-unlike-pass (reading entry)
  "A new UNLIKE-PASS of READING for ENTRY of *SCAN-MEASURES*, the tables of
its distances emptied."
  (destructuring-bind (key measure least times words fewer more) entry
    (declare (ignore words))
    (let* ((lines (unlike-reading-lines reading)) (widest (unlike-reading-widest reading))
           (kept (unlike-reading-kept reading)) (bend (unlike-reading-bend reading))
           (sits (member key '(:offset :turn)))
           (value (if sits (lambda (w) (- (word-box-baseline w) (funcall bend (word-centre w)))) measure))
           (usable (lambda (w) (and (funcall kept w) (<= (- (word-box-x1 w) (word-box-x0 w)) widest)
                                    (not (and sits (word-box-cut w)))))))
      (dolist (table (list (unlike-reading-near reading) (unlike-reading-two-sided reading)
                           (unlike-reading-far reading) (unlike-reading-line-near reading)
                           (unlike-reading-line-far reading)))
        (clrhash table))
      (%make-unlike-pass
       :key key :measure measure :least least :times times :fewer fewer :more more :sits sits :value value
       :usable usable
       :judged (case key
                 (:offset (lambda (w)
                            (and (<= (- (word-box-x1 w) (word-box-x0 w)) widest) (not (word-box-cut w))
                                 (wide-enough-p w))))
                 (:turn (lambda (w)
                          (and (<= (- (word-box-x1 w) (word-box-x0 w)) widest) (not (word-box-cut w))
                               (word-box-slope w))))
                 (t (lambda (w) (<= (- (word-box-x1 w) (word-box-x0 w)) widest))))
       :fallback (if sits (unlike-reading-tilt reading) 0)
       ;; where a word sits is set beside its line's shape; how it looks, beside its neighbours alone; on a page
       ;; lying flat, where a word sits is set beside a line of the page's tilt
       :points (if (and sits (not (unlike-reading-flat reading)))
                   (map 'simple-vector (lambda (line) (line-points line value usable)) lines)
                   (make-array (length lines) :initial-element #()))
       :straightness (make-array (length lines) :initial-element nil)))))

(defun pass-straight (reading pass w)
  "What places the word W on a line of the page's tilt, for a PASS of where
words sit, or how it looks."
  (if (unlike-pass-sits pass)
      (- (funcall (unlike-pass-value pass) w) (* (unlike-reading-tilt reading) (word-centre w)))
      (funcall (unlike-pass-measure pass) w)))

(defun line-sorted (reading pass line)
  "Set in READING's scratch the words of LINE that PASS sets beside others
\(OTHERS), their values (VALUES), sorted (SORTED), where each stands among
them (PLACES) and the middle of the others (MIDDLES). Returns how many."
  (let ((others (unlike-reading-others reading)) (values (unlike-reading-values reading))
        (order (unlike-reading-order reading)) (sorted (unlike-reading-sorted reading))
        (places (unlike-reading-places reading)) (middles (unlike-reading-middles reading))
        (n 0))
    (declare (type fixnum n))
    (loop for w across line
          when (funcall (unlike-pass-usable pass) w)
            do (setf (svref others n) w (aref values n) (float (pass-straight reading pass w) 1d0))
               (incf n))
    (dotimes (i n)
      (let ((v (aref values i)) (j i))
        (declare (type fixnum j))
        (loop while (and (plusp j) (> (aref values (aref order (1- j))) v))
              do (setf (aref order j) (aref order (1- j))) (decf j))
        (setf (aref order j) i)))
    (dotimes (k n)
      (setf (aref sorted k) (aref values (aref order k)) (aref places (aref order k)) k))
    (when (>= n 2)
      (dotimes (i n)
        (setf (aref middles i) (the double-float (middle-skipping sorted (aref places i) nil n)))))
    n))

(defun word-near-distance (reading pass word line about nears)
  "Note in READING how far WORD stands from its neighbours on LINE by PASS,
ABOUT being the lines about it: its distance (NEAR), whether it has
neighbours on both sides (TWO-SIDED), each side's distance (SIDES). Returns
NEARS, with the distance pushed when it has both."
  (multiple-value-bind (left right)
      (if (eq (unlike-pass-key pass) :turn)
          (let ((turn (turn-residual word about (unlike-reading-tilt reading)))) (values turn turn))
          (line-residuals word line (unlike-pass-value pass) (unlike-pass-usable pass) about
                          (unlike-pass-fallback pass)))
    (let ((both (both-sides left right)) (sides (unlike-reading-sides reading)))
      (when both
        (setf (gethash word (unlike-reading-near reading)) both
              (gethash word (unlike-reading-two-sided reading)) (and left right t))
        (when left
          (setf (aref sides (unlike-pass-n-sides pass)) (abs (float left 1d0)))
          (incf (unlike-pass-n-sides pass)))
        (when (and right (not (eq (unlike-pass-key pass) :turn)))
          (setf (aref sides (unlike-pass-n-sides pass)) (abs (float right 1d0)))
          (incf (unlike-pass-n-sides pass)))
        (when (and left right)
          (push (abs both) nears)
          (push (funcall (unlike-pass-measure pass) word) (unlike-pass-between pass)))))
    nears))

(defun word-far-distance (reading pass word n)
  "Note in READING how far WORD stands from the rest of its line by PASS, the
N words of the line in its scratch (LINE-SORTED), and how far the others
stand from the rest, both left out, the lower middle of them (LINE-FAR)."
  (let* ((others (unlike-reading-others reading)) (values (unlike-reading-values reading))
         (sorted (unlike-reading-sorted reading)) (places (unlike-reading-places reading))
         (scratch (unlike-reading-scratch reading))
         (at (position word others :end n)))
    (setf (gethash word (unlike-reading-far reading))
          (- (pass-straight reading pass word)
             (if at (aref (unlike-reading-middles reading) at) (middle-skipping sorted nil nil n)))
          (gethash word (unlike-reading-line-far reading))
          (let ((m 0) (skip (and at (aref places at))))
            (declare (type fixnum m))
            (dotimes (j n)
              (unless (eql j at)
                (setf (aref scratch m) (abs (- (aref values j) (middle-skipping sorted skip (aref places j) n))))
                (incf m)))
            (and (> m 1) (nth-least scratch m (floor (1- m) 2)))))))

(defun measure-line (reading pass line at)
  "Note in READING, by PASS, how far each word of LINE, the line AT, stands
from its neighbours and from the rest of its line, how straight and even
the line keeps, and how far its words typically stand from their
neighbours (LINE-NEAR)."
  (let* ((key (unlike-pass-key pass)) (usable (unlike-pass-usable pass))
         (about (lines-about (unlike-pass-points pass) at))
         (counted (count-if usable line))
         (n (line-sorted reading pass line))
         (nears '()))
    (loop for word across line
          when (and (funcall (unlike-pass-judged pass) word)
                    ;; the left one of a line of two is what the right one is set beside
                    (not (and (= counted 2) (not (eq key :turn)) (eq word (find-if usable line)))))
            do (setf nears (word-near-distance reading pass word line about nears))
               ;; beside the rest of its line, two words of it at least besides it
               (when (and (>= n 2) (not (eq key :turn))
                          (>= (- n (if (find word (unlike-reading-others reading) :end n) 1 0)) 2))
                 (word-far-distance reading pass word n)))
    ;; how far the words of the page stand from the rest of their lines, and how straight and even each line keeps,
    ;; the lower middle of its words' distances
    (when (and (not (eq key :turn)) (>= n 3))
      (let ((values (unlike-reading-values reading)) (middles (unlike-reading-middles reading))
            (fars (unlike-reading-fars reading)) (scratch (unlike-reading-scratch reading)))
        (dotimes (i n)
          (let ((d (abs (- (aref values i) (aref middles i)))))
            (setf (aref fars (unlike-pass-n-fars pass)) d)
            (incf (unlike-pass-n-fars pass))
            (setf (aref scratch i) d)))
        (setf (svref (unlike-pass-straightness pass) at) (nth-least scratch n (floor (1- n) 2)))))
    (let ((jitter (if (>= (length nears) 3) (median-of nears) 0)))
      (loop for word across line do (setf (gethash word (unlike-reading-line-near reading)) jitter)))))

(defun record-unlike (reading pass word off &optional block beside)
  "Note in READING that WORD is unlike the rest by PASS's measure, by OFF,
with BLOCK, the block of lines it is set apart with, :pair, or :row for a
word alone on its line set beside its row; kept on the word too for where it
sits. BESIDE, the words of its line that stand apart where it does not
\(OTHERS-APART), are kept after BLOCK when there are any."
  (let ((key (unlike-pass-key pass)))
    (when (eq key :offset) (setf (word-box-offset word) off))
    (when (eq key :turn) (setf (word-box-turn word) off))
    (let ((entry (or (assoc word (unlike-reading-out reading)) (car (push (list word) (unlike-reading-out reading))))))
      (unless (assoc key (cdr entry))
        (push (if (unlike-pass-sits pass)
                  (list key off 0 (if (minusp off) (unlike-pass-fewer pass) (unlike-pass-more pass)) block)
                  (let ((v (funcall (unlike-pass-measure pass) word)))
                    (list* key v (- v off) (if (minusp off) (unlike-pass-fewer pass) (unlike-pass-more pass)) block
                           (and beside (list beside)))))
              (cdr entry))))))

(defun near-off (reading pass word line at spread usual)
  "How far WORD of LINE, the line AT, stands from its neighbours by PASS
when that is far enough to name, else NIL: at the end of its line, beside
the words over and under it instead; SPREAD, how far words typically stand
from their neighbours, USUAL the measure of the words between neighbours."
  (let* ((near (unlike-reading-near reading)) (own (gethash word near))
         (bar (gethash word (unlike-reading-line-near reading))) (off own)
         (sits (unlike-pass-sits pass)) (measure (unlike-pass-measure pass)) (times (unlike-pass-times pass)))
    ;; at the end of its line: beside the words over and under it; the right one of a line of two on a flat page,
    ;; beside the left one alone
    (unless (or (gethash word (unlike-reading-two-sided reading))
                (and (unlike-reading-flat reading)
                     (= (count-if (lambda (w) (not (and sits (word-box-cut w)))) line) 2)))
      (let ((column (column-mates word (unlike-reading-lines reading) at near)))
        (if (>= (length column) 2)
            (let ((middle (median-of (mapcar (lambda (o) (gethash o near)) column))))
              (setf off (- own middle))
              (when (>= (length column) 3)
                (setf bar (max bar (median-of (mapcar (lambda (o) (abs (- (gethash o near) middle))) column)))))
              ;; how it looks, unlike the words over and under it, or the page's words between neighbours, the same
              ;; way
              (unless sits
                (let ((v (funcall measure word)))
                  (unless (some (lambda (apart)
                                  (and apart (plusp (* apart off)) (> (abs apart) (* times (max spread bar)))))
                                (list (- v (median-of (mapcar measure column))) (and usual (- v usual))))
                    (setf off nil)))))
            (setf off nil))))
    (and off (> (abs off) (* times (max spread bar))) (> (abs off) (unlike-pass-least pass)) off)))

(defun far-off (reading pass word at far-spread)
  "How far WORD of the line AT stands from the rest of its line by PASS,
when that is further than it and the lines about it keep straight and even,
two of those at least, else NIL; FAR-SPREAD, how far words typically stand
from the rest of their lines."
  (let* ((d (gethash word (unlike-reading-far reading))) (line (gethash word (unlike-reading-line-far reading)))
         (straightness (unlike-pass-straightness pass))
         (kept (loop for i from (max 0 (- at *scan-lines-about*))
                       to (min (1- (length (unlike-reading-lines reading))) (+ at *scan-lines-about*))
                     unless (= i at) when (svref straightness i) collect it))
         (bar (and d line (cdr kept) (* (unlike-pass-times pass) (max far-spread line (median-of kept))))))
    (and bar (> (abs d) bar) (> (abs d) (unlike-pass-least pass)) d)))

(defun others-apart (reading pass word line at off far-spread)
  "The other words of LINE, the line AT, that stand apart where WORD does
not, left to right, or NIL. WORD stands OFF from the rest of its line by
PASS, a look, yet within a quarter of OFF of the words over and under it
\(COLUMN-MATES, two at least). Each of the others stands the other way from
the words over and under it, three such words at least: by half of OFF or
more, by more than PASS's times the distance those words typically stand
from their middle, and by more than FAR-SPREAD, how far the page's words
typically stand from the rest of their lines. For a line of N words, N times
COLUMN-MATES."
  (let ((measure (unlike-pass-measure pass)) (usable (unlike-pass-usable pass)) (times (unlike-pass-times pass))
        (lines (unlike-reading-lines reading)) (have (unlike-reading-line-near reading)))
    (flet ((from-column (w least-mates)
             ;; how far W stands from its column's middle, and how far the column's words typically stand from it
             (let ((mates (column-mates w lines at have)))
               (when (>= (length mates) least-mates)
                 (let* ((measures (mapcar measure mates)) (middle (median-of measures)))
                   (values (- (funcall measure w) middle)
                           (median-of (mapcar (lambda (v) (abs (- v middle))) measures))))))))
      (let ((own (from-column word 2)))
        (and own
             (<= (abs own) (/ (abs off) 4))
             (loop for o across line
                   when (and (not (eq o word)) (funcall usable o)
                             (multiple-value-bind (theirs spread) (from-column o 3)
                               (and theirs (minusp (* theirs off))
                                    (>= (abs theirs) (/ (abs off) 2))
                                    (> (abs theirs) (max (* times spread) far-spread)))))
                     collect o))))))

(defun line-partner (reading pass word line off)
  "The other word of LINE, a line of two on a flat page, when WORD is unlike
by OFF only as set beside it, so that which of them moved cannot be told;
else NIL."
  (let ((sits (unlike-pass-sits pass)) (own (gethash word (unlike-reading-near reading))))
    (and (unlike-reading-flat reading)
         (not (eq (unlike-pass-key pass) :turn))
         own
         (eql off own)
         (not (gethash word (unlike-reading-two-sided reading)))
         (let ((pair (remove-if (lambda (w) (and sits (word-box-cut w))) line)))
           (and (= (length pair) 2) (find word pair) (find-if-not (lambda (w) (eq w word)) pair))))))

(defparameter *scan-row-share* 9/10
  "How much of a look's least difference a word alone on its line must
stand from the words of its row, in two looks at once, to be named
\(ROWS-UNLIKE). See doc/measures.org.")

(defparameter *scan-row-taller-most* 2
  "How many times as tall as the other, at most, either of two words may be
for them to stand in one row (WORD-ROWS): the words of a line share its
height, and a mark far taller than the words beside it, a logo, a stamp or
a heading, is no word of their line.")

(defun word-rows (lines usable judged)
  "A table of each word alone on its line to the words of its row, from left
to right, itself among them. A word is alone when it is JUDGED (a function
of a word) and no other word of its line of LINES (from SCAN-LINES) is
USABLE (a function of a word). Its row is the usable words of other lines
whose rows meet its own over more than half of the less tall of the two,
neither more than *SCAN-ROW-TALLER-MOST* times as tall as the other. A band
of lines too crooked to part, as a page photographed leaves them, is read
in pieces across (BAND-LINES), each piece a line of its own, and its words
have no neighbours but these. For N words, N log N to sort them, then a
step for each two whose rows meet."
  (let ((rows (make-hash-table :test 'eq)) (all '()))
    (loop for line across lines
          for count = (count-if usable line)
          do (loop for word across line
                   for mine = (funcall usable word)
                   do (cond ((and (funcall judged word) (= count (if mine 1 0)))
                             (setf (gethash word rows) (list word))
                             (push word all))
                            (mine (push word all)))))
    (when (plusp (hash-table-count rows))
      (let ((all (sort (coerce all 'simple-vector) #'< :key #'word-box-y0)))
        (flet ((tall (w) (- (word-box-y1 w) (word-box-y0 w))))
          (loop for i from 0 below (length all)
                for a = (svref all i)
                do (loop for j from (1+ i) below (length all)
                         for b = (svref all j)
                         while (< (word-box-y0 b) (word-box-y1 a))
                         do (when (and (or (gethash a rows) (gethash b rows))
                                       (> (* 2 (- (min (word-box-y1 a) (word-box-y1 b)) (word-box-y0 b)))
                                          (min (tall a) (tall b)))
                                       (<= (max (tall a) (tall b)) (* *scan-row-taller-most* (min (tall a) (tall b)))))
                              (when (and (gethash a rows) (funcall usable b)) (push b (gethash a rows)))
                              (when (and (gethash b rows) (funcall usable a)) (push a (gethash b rows))))))))
      (maphash (lambda (word row)
                 (setf (gethash word rows) (sort (coerce row 'simple-vector) #'< :key #'word-centre)))
               rows))
    rows))

(defun rows-unlike (reading pass spread)
  "Note in READING (ROW-WAYS), by PASS, a look, each word alone on its line
that stands apart from the words on both sides of its row (WORD-ROWS), the
same way from both, further than *SCAN-ROW-SHARE* of the look's least. A
look is read so only on a page that keeps even by it: the look's multiple of
SPREAD, how far the page's words typically stand from their neighbours, and
of how far the other words alone typically stand from the words on either
side of them, is within the least. Handwriting, whose words differ from one
to the next, is not. The word's own two sides are left out of that middle,
so that one or two such words on a page are judged too. For N such words,
N log N."
  (let* ((usable (unlike-pass-usable pass)) (measure (unlike-pass-measure pass))
         (rows (or (unlike-reading-rows reading)
                   (setf (unlike-reading-rows reading)
                         (word-rows (unlike-reading-lines reading) usable (unlike-pass-judged pass)))))
         (apart '()))
    (when (plusp (hash-table-count rows))
      (loop for line across (unlike-reading-lines reading)
            do (loop for word across line
                     for row = (gethash word rows)
                     do (when row
                          (multiple-value-bind (left right) (line-residuals word row measure usable '() 0)
                            (when (and left right) (push (list word left right) apart))))))
      (when apart
        (let* ((count (* 2 (length apart)))
               (sides (make-array count :element-type 'double-float))
               (order (make-array count :element-type 'fixnum))
               (places (make-array count :element-type 'fixnum))
               (sorted (make-array count :element-type 'double-float)))
          (loop for (nil left right) in apart
                for i from 0 by 2
                do (setf (aref sides i) (abs (float left 1d0)) (aref sides (1+ i)) (abs (float right 1d0))))
          (dotimes (i count) (setf (aref order i) i))
          (setf order (sort order #'< :key (lambda (i) (aref sides i))))
          (dotimes (k count) (setf (aref sorted k) (aref sides (aref order k)) (aref places (aref order k)) k))
          (loop for (word left right) in apart
                for i from 0 by 2
                for off = (both-sides left right)
                for typical = (max spread (or (middle-skipping sorted (aref places i) (aref places (1+ i)) count) 0))
                when (and (<= typical (/ (unlike-pass-least pass) (unlike-pass-times pass)))
                          (> (abs off) (* *scan-row-share* (unlike-pass-least pass))))
                  do (push (cons pass off) (gethash word (unlike-reading-row-ways reading)))))))))

(defun name-row-words (reading)
  "Name in READING the words alone on their lines that stand apart from the
words of their row in two looks at once (ROWS-UNLIKE), each by the looks
it was not found unlike the rest by already, its ways marked :ROW
\(RECORD-UNLIKE)."
  (let ((ways (unlike-reading-row-ways reading)))
    (when (plusp (hash-table-count ways))
      (loop for line across (unlike-reading-lines reading)
            do (loop for word across line
                     for found = (gethash word ways)
                     do (when (rest found)
                          (loop for (pass . off) in (reverse found)
                                do (record-unlike reading pass word off :row))))))))

(defun read-measure (reading pass)
  "Read the words of READING by PASS: each word's distances first, then
each word unlike the rest, beside its neighbours or else beside the rest of
its line, and, for how a word looks, the words alone on their lines beside
their rows (ROWS-UNLIKE) and the blocks of lines set apart together where
the paper's light is even."
  (let ((lines (unlike-reading-lines reading)) (least (unlike-pass-least pass)) (times (unlike-pass-times pass)))
    (loop for line across lines for at from 0 do (measure-line reading pass line at))
    (let* ((n-sides (unlike-pass-n-sides pass)) (n-fars (unlike-pass-n-fars pass))
           (spread (max (if (plusp n-sides) (nth-least (unlike-reading-sides reading) n-sides (floor n-sides 2)) 0)
                        (/ least 6)))
           (far-spread (max (if (plusp n-fars) (nth-least (unlike-reading-fars reading) n-fars (floor n-fars 2)) 0)
                            (/ least 6)))
           (usual (and (unlike-pass-between pass) (median-of (unlike-pass-between pass)))))
      (loop for line across lines for at from 0
            do (loop for word across line
                     for near = (and (gethash word (unlike-reading-near reading))
                                     (near-off reading pass word line at spread usual))
                     for off = (or near (far-off reading pass word at far-spread))
                     when off
                       do (let ((partner (line-partner reading pass word line off)))
                            (if partner
                                (progn (record-unlike reading pass word off :pair)
                                       (record-unlike reading pass partner (- off) :pair))
                                (record-unlike reading pass word off nil
                                               (and (not near) (not (unlike-pass-sits pass))
                                                    (others-apart reading pass word line at off far-spread)))))))
      (unless (unlike-pass-sits pass) (rows-unlike reading pass spread))
      ;; how it looks: blocks of lines set apart together, their ink set beside the paper's light; a block of ink
      ;; alone is kept until the others are known
      (when (and (unlike-reading-light reading) (not (unlike-pass-sits pass)))
        (let* ((key (unlike-pass-key pass)) (aside (unlike-reading-aside reading))
               (blocks (if (eq key :ink)
                           (regions-unlike lines (lambda (w) (unlike-lit reading w (word-box-ink w)))
                                           (max (/ least 2) (* times 1/2 far-spread)) aside)
                           (regions-unlike lines (unlike-pass-measure pass) (max (/ least 2) (* times far-spread))
                                           aside))))
          (dolist (block blocks)
            (if (eq key :ink)
                (push block (unlike-reading-inked reading))
                (loop for (word . d) in block
                      unless (assoc word (unlike-reading-out reading))
                        do (record-unlike reading pass word d block)))))))))

(defun name-inked-blocks (reading)
  "Name in READING the blocks set apart by their ink alone where their paper,
edges or grain stand apart too."
  (destructuring-bind (key measure least times words fewer more) (assoc :ink *scan-measures*)
    (declare (ignore least times words))
    (loop for block in (reverse (unlike-reading-inked reading))
          when (or (some (lambda (pair)
                           (some (lambda (way) (and (member (first way) '(:edges :noise)) (consp (fifth way))))
                                 (cdr (assoc (car pair) (unlike-reading-out reading)))))
                         block)
                   (paper-apart-p block (unlike-reading-lines reading)
                                  (lambda (w) (unlike-lit reading w (word-box-paper w)))))
            do (loop for (word . d) in block
                     unless (assoc word (unlike-reading-out reading))
                       do (let ((v (funcall measure word)))
                            (push (list word (list key v (- v d) (if (minusp d) fewer more) block))
                                  (unlike-reading-out reading)))))))

(defun words-unlike (lines tilt kept &optional flat light (bend (constantly 0)) (aside (constantly nil)))
  "One reading of the words of LINES (from SCAN-LINES), the page's lines
falling TILT for each pixel across, by each measure of *SCAN-MEASURES*, as
UNLIKE-WORDS gives them. Only the words KEPT says (a function of a word)
are set beside others. On a FLAT page the line's shape is not taken from
the lines about it, but from the page's TILT and its BEND (a function of a
column, what all its lines rise or fall by there, PAGE-TREND). Blocks of
lines set apart together (REGIONS-UNLIKE) are found only where the paper's
light is even, LIGHT then being how it falls across the page
\(LIGHT-TREND), else NIL. Their ink is set beside the paper's light there.
A block set apart by its ink alone is named only where its paper
\(PAPER-APART-P), edges or grain stand apart too. Words ASIDE says (a
function of a word) are set beside no block of others (REGIONS-UNLIKE). A
word alone on its line is set beside the words of its row, and named when
it stands apart from them in two looks at once (NAME-ROW-WORDS)."
  (let ((reading (make-unlike-reading lines tilt kept flat light bend aside)))
    (dolist (entry *scan-measures*)
      (job-check-stop)
      ;; a character's foot is set beside its neighbours' by CHARACTERS-UNLIKE
      (unless (eq (first entry) :character)
        (read-measure reading (make-unlike-pass reading entry))))
    (name-inked-blocks reading)
    (name-row-words reading)
    (let ((out (unlike-reading-out reading)))
      (dolist (entry out) (setf (cdr entry) (nreverse (cdr entry))))
      (nreverse out))))

(defparameter *scan-region-paper* 2
  "How many grey levels the paper of a block of lines set apart by its ink
must stand apart from the paper of the lines about it, the same way, for
the block to be named (PAPER-APART-P).")

(defun paper-apart-p (block lines paper)
  "True when the words of BLOCK, each (WORD . HOW-FAR), set apart together
by their ink, stand apart by PAPER (a function of a word) too, the same
way, by *SCAN-REGION-PAPER* or more: the middle of theirs set beside the
middle of the words over or under the block in the three lines above it
and below it. A band printed again or a block pasted brings its paper
with it; a line printed in a second pass of the press, or in bold, has
the page's paper."
  (let* ((at (lambda (word) (position-if (lambda (line) (find word line)) lines)))
         (rows (mapcar (lambda (pair) (funcall at (car pair))) block))
         (top (reduce #'min rows)) (bottom (reduce #'max rows))
         (x0 (reduce #'min block :key (lambda (pair) (word-box-x0 (car pair)))))
         (x1 (reduce #'max block :key (lambda (pair) (word-box-x1 (car pair)))))
         (about (loop for i from (max 0 (- top 3)) to (min (1- (length lines)) (+ bottom 3))
                      unless (<= top i bottom)
                        append (loop for o across (svref lines i)
                                     when (and (< (word-box-x0 o) x1) (> (word-box-x1 o) x0))
                                     collect (funcall paper o))))
         (way (median-of (mapcar #'cdr block))))
    (and about
         (let ((d (- (median-of (mapcar (lambda (pair) (funcall paper (car pair))) block)) (median-of about))))
           (and (>= (abs d) *scan-region-paper*) (plusp (* d way)))))))

;;; How a word is set apart
;;;
;;; A word is set beside its neighbours along its line, *SCAN-NEIGHBOURS* on each
;;; side. First, where it sits, with the shape of its line between them taken from
;;; the lines about it (SIDE-RESIDUAL), so that lines bowed, turned or seen at a
;;; slant set no word apart. On a page that lies flat (FLAT-PAGE-P) it is taken
;;; along the page's tilt and the bow all its lines share (PAGE-TREND), so that
;;; words moved together in the lines about it do not hide it. Second, how it looks,
;;; beside its neighbours' alone, so that light and focus, which change little from
;;; word to word, set none apart either. A word between neighbours on both sides
;;; stands apart only by a step away from both the same way (BOTH-SIDES). A word at
;;; the end of its line, the right one of a line of two, is set beside its neighbour
;;; as the words at the end of the lines above and below are beside theirs, two of
;;; them at least (COLUMN-MATES). It stands apart by how far that differs from
;;; theirs. It stands apart by how it looks only when it is also unlike those words
;;; themselves, or the page's words between neighbours, the same way. With none, it
;;; is not judged so. On a page that lies flat (FLAT-PAGE-P), the right word of a
;;; line of two, a label and its value, is set beside the left one alone, along the
;;; page's tilt. It must stand further off than the least the measure counts. It
;;; must stand further than its multiple of how far the page's words typically stand
;;; from what one side of their neighbours says. It must stand further than its
;;; multiple of how far the words of its line between neighbours stand from theirs
;;; (three at least). And it must stand further than its multiple of how far the
;;; words over and under it differ from each other (three at least). Whichever is
;;; most holds.
;;;
;;; A word is also set beside the rest of its line as a whole, two other words
;;; of it at least: where it sits, beside the line of the page's tilt through
;;; them; how it looks, beside the middle of them. It stands apart so by its
;;; multiple of the most of three measures. The first is how far the page's
;;; words typically stand from the rest of their lines. The second is how far
;;; the other words of its line stand from one another, the lower middle of
;;; them. The third is how straight and even the lines about it keep,
;;; *SCAN-LINES-ABOUT* either side, the middle of them. Two of those must be
;;; measured at least, else it is not set beside its line so. A line that bows
;;; or darkens along itself, or among lines that do, keeps its words from
;;; being set apart so.
;;;
;;; Words that look unlike the words over and under them (COLUMN-MATES, four at
;;; least) by half the least a word alone needs, and by the multiple of how far
;;; the page's words stand from the rest of their lines, the same way, form a
;;; region. It needs four of them at least in lines next to each other and over
;;; or under one another, with words not so over and under them. Such a region
;;; is set apart together, as a picture editor's smoothing or a patch leaves
;;; one. It is named where the paper's light is even once its smooth fall
;;; across the page is taken out (LIGHT-TREND, EVEN-LIGHT-P), as a scanner's is
;;; (REGIONS-UNLIKE). The words of BANDS, the page's bands of paper set apart
;;; (PAPER-BANDS), are over or under no block of others, so that the lines next
;;; to a band are not set apart the other way by it. Their ink is set beside
;;; the light where they stand; a block set apart by its ink alone is named
;;; only where its paper, edges or grain stand apart too (PAPER-APART-P), and
;;; each block is one finding.
;;;
;;; Its baseline is judged only for a word three times as wide as its line is
;;; tall (WIDE-ENOUGH-P), its turn for one whose slope is told; neither for a
;;; word of a line cut from lines that touch, nor is that word a neighbour for
;;; them, its baseline being where the cut fell. A word more than
;;; *SCAN-WIDEST-WORD* times as wide as the page's words typically are is not
;;; judged, nor set beside others. Words of a line less than half as tall as
;;; the page's lines typically are (dots, a rule's remains, the paper's edge)
;;; are not judged, nor set beside others.

(defun unlike-words (words &optional bands)
  "Those of WORDS (WORD-BOXes) that stand apart from the words beside them,
each (WORD (KEY OWN USUAL MORE-OR-LESS-WORDS)...), by each measure of
*SCAN-MEASURES*, read twice: the second time the words the first found are
no one's neighbours, so that two or three words pasted side by side or in
a column do not hide each other. A word alone on its line, what a band
of lines read in pieces across leaves, is set beside the words of its row
instead, and named when two looks at once set it apart (ROWS-UNLIKE).
Then, on a page that lies flat (FLAT-PAGE-P), columns set off their lines
together are added (WITH-COLUMNS).

OWN is how far the word's baseline is from its line's, in pixels, or how far
it is turned, in degrees, its USUAL 0; for the others, its own measure, and
USUAL what it is set beside. After them a way keeps the block of lines the
word is set apart with (a list), :pair, :row for a word alone on its line set
beside its row, or NIL; then the words of its line that stand apart where it
does not (OTHERS-APART), or NIL; and, for a character off its line
\(CHARACTERS-UNLIKE), the GLYPH. NIL for a page of fewer than 12 words."
  (when (>= (length words) 12)
    (let* ((tall (median-of (mapcar (lambda (w) (- (word-box-y1 w) (word-box-y0 w))) words)))
           (lines (scan-lines (remove-if (lambda (w) (< (* 2 (- (word-box-y1 w) (word-box-y0 w))) tall)) words)))
           (slopes (remove nil (mapcar #'word-box-slope words)))
           (tilt (if slopes (median-of slopes) 0))
           ;; what all the lines rise or fall by across the page, as a page bowed in a scanner bends them
           (trend (page-trend lines (lambda (w) (- (word-box-baseline w) (* tilt (word-centre w))))
                              (lambda (w) (not (word-box-cut w)))))
           (bow (bow-p trend (reduce #'min words :key #'word-box-x0) (reduce #'max words :key #'word-box-x1)))
           (flat (or (flat-page-p lines tilt) (and bow (flat-page-p lines tilt trend *scan-bow-lines*))))
           (bend (if (and flat bow) trend (constantly 0)))
           ;; the light across the page, where it falls evenly once its smooth trend is taken out
           (light (let ((light (light-trend words))) (and (even-light-p words light) light)))
           (aside (lambda (w) (let ((y (* 1/2 (+ (word-box-y0 w) (word-box-y1 w)))))
                                (some (lambda (b) (<= (paper-band-top b) y (paper-band-bottom b))) bands))))
           (first (words-unlike lines tilt (constantly t) flat light bend aside)))
      (if first
          (let* ((found (let ((found (make-hash-table :test 'eq)))
                          (dolist (entry first found) (setf (gethash (car entry) found) t))))
                 (second (words-unlike lines tilt (lambda (w) (not (gethash w found))) flat light bend aside))
                 ;; two words set beside each other alone, found together, are no one's neighbours the
                 ;; second time: kept as the first reading found them
                 (both (append second
                               (remove-if (lambda (entry) (or (assoc (car entry) second)
                                                              (notany (lambda (way) (eq (fifth way) :pair))
                                                                      (cdr entry))))
                                          first))))
            (if flat (with-columns both lines tilt trend) both))
          (if flat (with-columns first lines tilt trend) first)))))

(defun with-columns (found lines tilt trend)
  "FOUND, the words UNLIKE-WORDS found unlike, each (WORD WAY...), with the
words of LINES (from SCAN-LINES, the page's lines falling TILT for each pixel
across and rising or falling together by TREND, PAGE-TREND) in columns set off
their lines together (COLUMNS-UNLIKE) given a lower or a higher baseline too, as
the measure :OFFSET of *SCAN-MEASURES* says."
  (destructuring-bind (key measure least times words fewer more) (assoc :offset *scan-measures*)
    (declare (ignore measure words))
    (dolist (pair (columns-unlike lines (lambda (w) (- (word-box-baseline w) (* tilt (word-centre w))))
                                  (lambda (w) (not (word-box-cut w))) times least trend)
                  found)
      (destructuring-bind (word d either) pair
        (let ((entry (or (assoc word found) (car (push (list word) found)))))
          (unless (assoc key (cdr entry))
            (setf (word-box-offset word) d)
            (setf (cdr entry)
                  (append (cdr entry) (list (list key d 0 (if (minusp d) fewer more) (and either :pair)))))))))))

;;; Characters off their line
;;;
;;; A character pasted by hand into a figure or a word sits where the forger put
;;; it, often a pixel or so off the line the type set its neighbours on. Each
;;; character's foot is read to a fraction of a row (GLYPH-FOOT). How far prints
;;; of its shape typically fall below their line (round letters and figures
;;; overshoot it, tails reach under it) is taken out, from the other prints of
;;; its shape on the page (PAGE-SHAPES, SHAPE-GROUPS). What is left is set
;;; beside the straight line through the same of its neighbours on its line,
;;; never itself. A character is named when it lies further from that line than
;;; the least the measure counts, and further than its multiple of how far the
;;; page's characters typically lie from theirs: the page's own evenness, not a
;;; size in pixels, tells a paste apart.

(defparameter *character-neighbours* 5
  "How many characters on each side of a character, the nearest first, give
the line its foot is set beside (CHARACTER-OFFSETS).")

(defparameter *character-prints-least* 4
  "The fewest prints of a shape a page must hold for its characters' feet to
be judged: the fall of the shape below its line is told by the others.")

(defun glyph-foot (glyph paper ink)
  "Where GLYPH's ink ends below, in rows of its picture to a fraction of a
row. Going up from under its box, it is where the darkest pixel of a row,
counted from PAPER to INK (its word's greys) as 0 to 1, first passes a
half, read between the middles of the two rows about it. NIL when no row
of its box passes a half."
  (let* ((pixels (glyph-pixels glyph)) (across (glyph-width glyph))
         (w (glyph-box-width glyph)) (h (glyph-box-height glyph))
         (paper (float paper 1f0)) (span (max 1f0 (- paper (float ink 1f0)))))
    (declare (type grey-pixels pixels) (type fixnum across w h) (type single-float paper span))
    (flet ((cover (j)
             ;; the darkest pixel of row J of the cut, from 0 at paper to 1 at ink
             (let ((least 255))
               (declare (type fixnum least))
               (loop for i from (+ (* j across) 2) below (+ (* j across) 2 w)
                     do (setf least (min least (aref pixels i))))
               (min 1f0 (max 0f0 (/ (- paper least) span))))))
      ;; within its cut (GLYPH-CUT) the box begins two rows down
      (let ((below (cover (+ h 2))))
        (if (>= below 0.5f0)
            (+ (glyph-y0 glyph) h 0.5f0)
            (loop for j from (+ h 1) downto 2
                  for here = (cover j)
                  when (>= here 0.5f0)
                    return (- (+ (glyph-y0 glyph) (- j 2) 1) (/ (- 0.5f0 below) (max 0.001f0 (- here below))))
                  do (setf below here)))))))

(defun straight-through (points)
  "The straight line through POINTS, each (X . Y), as a function of X: by
least squares, then again without the points more than three times as far
from it as the points typically are (and more than a twentieth), when five
or more were given and three are left. Level through their mean for fewer
than three or for points all in one column; NIL for none."
  (labels ((fit (points)
             (let ((n 0) (sx 0d0) (sy 0d0))
               (declare (type fixnum n) (type double-float sx sy))
               (loop for (x . y) in points do (incf n) (incf sx x) (incf sy y))
               (when (plusp n)
                 (let* ((mx (/ sx n)) (my (/ sy n)) (sxx 0d0) (sxy 0d0))
                   (declare (type double-float mx my sxx sxy))
                   (loop for (x . y) in points do (incf sxx (* (- x mx) (- x mx))) (incf sxy (* (- x mx) (- y my))))
                   (let ((slope (if (and (>= n 3) (> sxx 1d-6)) (/ sxy sxx) 0d0)))
                     (lambda (x) (+ my (* slope (- x mx))))))))))
    (let ((line (fit points)))
      (if (or (null line) (< (length points) 5))
          line
          (let* ((typical (median-of (mapcar (lambda (p) (abs (- (cdr p) (funcall line (car p))))) points)))
                 (bar (max 0.05d0 (* 3 typical)))
                 (kept (remove-if (lambda (p) (> (abs (- (cdr p) (funcall line (car p)))) bar)) points)))
            (if (>= (length kept) 3) (fit kept) line))))))

(defun shape-falls (scan feet tall)
  "How far below its line each print of SCAN's characters typically falls, as
a hash table of characters to the middle fall of the other prints of their
shape (PAGE-SHAPES, SHAPE-GROUPS), in pixels. FEET gives each character
judged its foot made level and the line its foot is first set beside (each
as (FOOT . LINE), LINE a function of a column), and TALL is the page's upper
height (UPPER-HEIGHT). A print more than a pixel wider, narrower, taller or
shorter than its group's middle is of no shape here; only falls within
three twentieths of TALL of the line count, and a group of fewer than
*CHARACTER-PRINTS-LEAST* such prints, or whose prints stray more than a
pixel from their middle, gives none."
  (let ((out (make-hash-table :test 'eq)))
    (dolist (size (page-shapes scan) out)
      (dolist (group (shape-groups (cdr size)))
        (let* ((glyphs (loop for s in group for g = (shape-glyph s) when (gethash g feet) collect g))
               (wide (median-of (mapcar (lambda (g) (glyph-box-width g)) glyphs)))
               (high (median-of (mapcar (lambda (g) (glyph-box-height g)) glyphs)))
               (falls (loop for g in glyphs
                            for (foot . line) = (gethash g feet)
                            for fall = (- foot (funcall line (* 1/2 (+ (glyph-x0 g) (glyph-x1 g)))))
                            when (and (<= (abs (- (glyph-box-width g) wide)) 1)
                                      (<= (abs (- (glyph-box-height g) high)) 1)
                                      (<= (abs fall) (* 3/20 tall)))
                              collect (cons g fall))))
          (when (>= (length falls) *character-prints-least*)
            (let* ((sorted (coerce (sort falls #'< :key #'cdr) 'simple-vector))
                   (amounts (map 'simple-vector #'cdr sorted))
                   (n (length sorted))
                   (middle (svref amounts (floor n 2))))
              (when (<= (median-of (map 'list (lambda (a) (abs (- a middle))) amounts)) 1)
                ;; the middle of the others, its own left out
                (dotimes (rank n)
                  (setf (gethash (car (svref sorted rank)) out) (middle-skipping amounts rank nil n)))))))))))

(defun character-offsets (scan &optional (aside (constantly nil)))
  "How far the foot of each character of SCAN (a SCAN-PICTURE) lies from
the line its neighbours stand on, each (GLYPH . OFF), OFF in pixels below
that line (above, when less than 0). Its foot (GLYPH-FOOT) is made level
with the page's tilt and its shape's own fall below its line taken out
\(SHAPE-FALLS). Its neighbours are *CHARACTER-NEIGHBOURS* on each side on
its line, three at least, with feet so told; the line is the straight line
through theirs (STRAIGHT-THROUGH). Characters as they were found count, a
mark standing alone among them (a figure alone in a table's cell), not
pieces of letters joined by the blur, nor the characters of marks too faint
to be letters, nor those under nine twentieths of the page's upper height
\(UPPER-HEIGHT). The characters of words ASIDE says (a function of a word)
are neither judged nor anyone's neighbours: a word moved whole is named by
where it sits, and would set its neighbours' characters apart the other
way. None on a black and white page, whose feet one bit reads too
roughly."
  (let* ((tilt (or (scan-picture-tilt scan) 0))
         (glyphs (remove-if (lambda (g) (or (glyph-split g) (null (glyph-word g)) (word-box-faint (glyph-word g))
                                            (funcall aside (glyph-word g))))
                            (scan-picture-glyphs scan)))
         (tall (upper-height glyphs))
         (lines (make-hash-table :test 'equal))
         (feet (make-hash-table :test 'eq))
         (offs '()))
    (when (and tall (not (black-and-white-detail-p (scan-picture-detail scan))))
      ;; each character's foot made level, in its line: the words of one column and one top (SCAN-LINES)
      (dolist (g glyphs)
        (when (>= (glyph-box-height g) (* 9/20 tall))
          (let* ((word (glyph-word g)) (foot (glyph-foot g (word-box-paper word) (word-box-ink word))))
            (when foot
              (push (cons g (- foot (* tilt 1/2 (+ (glyph-x0 g) (glyph-x1 g)))))
                    (gethash (cons (word-box-column word) (word-box-y0 word)) lines))))))
      ;; the line each one's foot is first set beside: through the feet of its line near their middle
      (loop for members being the hash-values of lines
            do (let* ((middle (median-of (mapcar #'cdr members)))
                      (line (straight-through
                             (loop for (g . foot) in members
                                   when (< (abs (- foot middle)) (* 1/4 tall))
                                     collect (cons (* 1/2 (+ (glyph-x0 g) (glyph-x1 g))) (float foot 1d0))))))
                 (when line
                   (loop for (g . foot) in members do (setf (gethash g feet) (cons foot line))))))
      (let ((falls (shape-falls scan feet tall)))
        (loop for members being the hash-values of lines
              do (let ((told (coerce (sort (loop for (g . foot) in members
                                                 for fall = (gethash g falls)
                                                 when fall
                                                   collect (cons (* 1/2 (+ (glyph-x0 g) (glyph-x1 g)))
                                                                 (cons g (float (- foot fall) 1d0))))
                                           #'< :key #'car)
                                     'simple-vector)))
                   (dotimes (i (length told))
                     (let ((near (loop for k from (max 0 (- i *character-neighbours*))
                                         to (min (1- (length told)) (+ i *character-neighbours*))
                                       unless (= k i)
                                         collect (cons (car (svref told k)) (cddr (svref told k))))))
                       (when (>= (length near) 3)
                         (destructuring-bind (x g . foot) (svref told i)
                           (push (cons g (- foot (funcall (straight-through near) x))) offs)))))))))
    offs))

(defun characters-unlike (scan)
  "The characters of SCAN (a SCAN-PICTURE) whose feet lie off the line their
neighbours stand on (CHARACTER-OFFSETS), each (WORD (:CHARACTER OFF 0 WORDS NIL
NIL GLYPH)) as UNLIKE-WORDS gives its words: GLYPH, the character, in WORD, OFF
how far its foot lies below that line (above, when less than 0), in pixels, and
WORDS how it is said (*SCAN-MEASURES*). It is named when OFF is the least of
:CHARACTER in *SCAN-MEASURES* or more, and its multiple of the middle of how far
the page's characters lie from theirs (a sixth of the least at least); the page
must hold ten such characters. A word with more than one is given the furthest
by its multiple. The words SCAN's words unlike the rest already set apart by
where they sit (:OFFSET, :TURN) are set aside (CHARACTER-OFFSETS)."
  (destructuring-bind (key measure least times words fewer more) (assoc :character *scan-measures*)
    (declare (ignore measure words))
    (let ((offs (character-offsets
                 scan
                 (let ((sits (make-hash-table :test 'eq)))
                   (loop for (word . ways) in (scan-picture-odd scan)
                         when (some (lambda (way) (member (first way) '(:offset :turn))) ways)
                           do (setf (gethash word sits) t))
                   (lambda (word) (gethash word sits))))))
      (when (>= (length offs) 10)
        (let ((typical (max (/ least 6) (median-of (mapcar (lambda (o) (abs (cdr o))) offs))))
              (out '()))
          (loop for (g . off) in offs
                for score = (/ (abs off) typical)
                when (and (>= (abs off) least) (>= score times))
                  do (let ((entry (assoc (glyph-word g) out)))
                       (when (or (null entry) (> score (/ (abs (second (second entry))) typical)))
                         (setf out (cons (list (glyph-word g) (list key off 0 (if (minusp off) fewer more) nil nil g))
                                         (remove entry out))))))
          out)))))

(defstruct (scan-picture (:copier nil) (:predicate nil))
  "A scanned picture of a page, read. PAGE is the page and MARK the picture as
it draws it. WIDTH and HEIGHT are its pixels. TILT is how far its lines fall for
each pixel across. ODD is its words unlike the rest (UNLIKE-WORDS), each (WORD
\(KEY OWN USUAL WORDS)...), and the words holding a character off its line
\(CHARACTERS-JUDGED). GLYPHS is its characters (WORD-GLYPHS). PAPER is how far
its blank paper strays and PAPER-GRAIN how far it strays pixel by pixel
\(BLANK-PAPER-NOISE); RULED is true when it was drawn on a grid (RULED-GRID-P).
RULES is how many pixels of rules were taken out of it (WITHOUT-RULES) and INK
how many of ink were left. TALL-BANDS is how many bands of rows too tall to be
lines were left unread (PICTURE-WORDS). CHARACTERS is about how many characters
its ink holds, its ink once the rules are taken out over its characters' middle
ink (NIL when none is found). UNREAD is true when no words could be read from it
at all. JUDGED is true when its grain was judged (SCANS-READ), that is, its
characters differ as prints do, and it was not drawn by a program. TWIN is the
SCAN-PICTURE read before it whose picture is kept in the file the same octet for
octet and drawn alike, decodes to the same pixels, or shows the same page again
with its pixels a little changed (SCAN-PICTURES), its characters left to that
one's. NEAR is, for a TWIN that shows its page again a little changed
\(NEAR-TWIN), how many of its characters were set beside the twin's, the boxes
\(X0 Y0 X1 Y1) of those unlike the twin's at their place, and its marks unlike
the twin's (MARKS-NOT-SHOWN-BEFORE), the only marks it keeps; NIL else. DRAWN
is :FLAT or :RULED when it was drawn by a program, not scanned (SCANS-READ):
flat (DRAWN-FLAT-P) or on a grid (DRAWN-RULED-P); NIL else. BANDS is its bands
of rows whose paper stands apart from the paper above and below them
\(PAPER-BANDS). DETAIL is how much detail its pixels hold (PICTURE-DETAIL).
RENDERED is true when the whole page is this one picture, drawn by a program
from a page whose text it would have kept as text (RENDERED-PAGE-P). ONCE-JPEG
is the corner its grid of JPEG blocks begins at, (COLUMN ROW), when it is kept
without loss but was once saved as a JPEG (JPEG-HISTORY), else NIL. TRACES is
its local traces by kind (LOCAL-TRACES): its regions whose traces of a JPEG save
fall short of the rest of it, its regions of paper painted over, and what
setting it beside the pictures its page drew before gave, each list or the
condition measuring it failed with. GRID is how strongly its flat parts carry
the pattern an image generator leaves (SCAN-GENERATOR-GRID), NIL for a picture
kept as a JPEG or one that cannot be measured. COPIED is its regions of paper
alike with paper elsewhere on it (SCAN-COPIED-PAPER), NIL for a picture not
searched. LAYER is its page's invisible text layer set against its pixels
\(SCAN-LAYER), NIL for a page with none. MARKS is its marks as large as a
signature or a stamp (SCAN-INK-MARKS), the condition finding them failed with,
or :LET-GO when they were let go to keep the pixels of the file's marks bounded
\(MARKS-KEPT). PIXELS-KEY is its size and the hashes of its grey levels and
colours, the same for two pictures that decode to the same pixels
\(SCAN-PICTURES)."
  page mark width height tilt odd glyphs paper paper-grain ruled (rules 0) (ink 0)
  (tall-bands 0) characters unread judged twin near drawn bands detail rendered once-jpeg traces grid copied layer
  (marks '()) pixels-key)

(defun bands-lifted (grey width height tilt bands)
  "A copy of the scanned picture GREY (WIDTH by HEIGHT, its lines
falling TILT for each pixel across) with the rows of each of BANDS
\(PAPER-BANDS) whose paper is darker than the paper about it lifted to
it, each grey times the paper about it over its own. So a band printed
far darker than the page, whose paper lies under the level its ink is
told by, is read at the page's level as the rest is. NIL when none is
darker."
  (declare (type grey-pixels grey) (type fixnum width height))
  (let ((darker (remove-if-not (lambda (b) (< (paper-band-paper b) (min (paper-band-above b) (paper-band-below b))))
                               bands)))
    (when darker
      (let ((out (copy-seq grey))
            (fall (let ((slope (if (< (abs tilt) 0.0003) 0 tilt)) (fall (make-array width :element-type 'fixnum)))
                    (dotimes (x width fall) (setf (aref fall x) (round (* slope x)))))))
        (dolist (band darker out)
          (let ((times (/ (* 1/2 (+ (paper-band-above band) (paper-band-below band))) (max 1 (paper-band-paper band)))))
            (loop for r from (paper-band-top band) below (paper-band-bottom band)
                  do (dotimes (x width)
                       (let ((y (+ r (aref fall x))))
                         (when (< -1 y height)
                           (let ((i (+ (* y width) x)))
                             (setf (aref out i) (min 255 (round (* times (aref grey i))))))))))))))))

;;; Coloured ink is told by its colours lying far apart: a scanner's grain in
;;; black ink and white paper, and a JPEG's colour fringes, stay under it.

(defparameter *coloured-ink-least* 80
  "How far apart, at least, the strongest and weakest of a pixel's red,
green and blue lie (each 0 to 255) for it to be read as coloured ink by
its darkest colour (COLOURED-INK-DARKENED). See doc/measures.org.")

(defun coloured-ink-darkened (grey colours level counts)
  "GREY, the grey levels of a scanned picture in COLOURS (OCTETS . CHANNELS),
with its ink read by its darkest colour, as a new grey picture; NIL when it
holds no faint coloured ink. Ink is what is darker than halfway from LEVEL, the
grey parting ink from paper, to the middle grey of its pixels, its paper
\(COUNTS, the pixels counted by grey level); every pixel of it is read so, that
a character's greys keep to one rule. Faint coloured ink lies
*COLOURED-INK-LEAST* apart or more in its colours and reads in grey no darker
than a faint mark, halfway from the picture's darkest fiftieth of ink to LEVEL
\(as PICTURE-WORDS reads marks too faint to be letters), though its darkest
colour is darker than that: a red or blue ink of a light shade, whose green or
red is as dark as type. A picture needs 20 such pixels. A pale ground, a
highlighter's yellow or a form's tint, is lighter than the halfway grey and
keeps its grey."
  (declare (type grey-pixels grey) (type fixnum level))
  (destructuring-bind (octets . channels) colours
    (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum channels))
    (let* ((paper (counted-level counts (ceiling (reduce #'+ counts) 2)))
           (core (core-grey counts level))
           (faint (floor (+ core level) 2))
           (dark (floor (+ level paper) 2))
           (out (copy-seq grey))
           (faint-ink 0))
      (declare (type fixnum paper core faint dark faint-ink))
      (dotimes (i (length grey))
        (let ((g (aref grey i)))
          (when (< g dark)
            (let* ((at (* i channels))
                   (r (aref octets at)) (gr (aref octets (+ at 1))) (b (aref octets (+ at 2)))
                   (least (min r gr b)))
              (when (and (>= g faint) (< least faint) (>= (- (max r gr b) least) *coloured-ink-least*))
                (incf faint-ink))
              (setf (aref out i) (min g least))))))
      (and (>= faint-ink 20) out))))

(defun coloured-glyphs (grey colours width height level skipped counts glyphs)
  "The characters of faint coloured ink of a scanned picture GREY (WIDTH by
HEIGHT) in COLOURS that reading it in grey left out: those read from it with its
coloured ink by its darkest colour (COLOURED-INK-DARKENED) not among GLYPHS, its
characters read in grey (GLYPHS-OUTSIDE). LEVEL, SKIPPED and COUNTS are as
PAGE-LEVEL gives them for GREY. Each keeps its pixels as so read, so that copies
among them are found alike. The rest of the page is read as it is."
  (let ((darkened (coloured-ink-darkened grey colours level counts)))
    (when darkened
      (let ((reading (picture-words darkened width height level skipped
                                    (grey-histogram darkened :width width :skipped skipped))))
        (when reading
          (glyphs-outside (picture-reading-glyphs reading) glyphs))))))

(defun characters-judged (scan)
  "SCAN, a SCAN-PICTURE read, with its characters whose feet lie off their
line (CHARACTERS-UNLIKE) among its words unlike the rest, each as a way of
the word it is in."
  (dolist (entry (characters-unlike scan) scan)
    (destructuring-bind (word way) entry
      (let ((odd (assoc word (scan-picture-odd scan))))
        (if odd
            (setf (cdr odd) (append (cdr odd) (list way)))
            (setf (scan-picture-odd scan) (append (scan-picture-odd scan) (list (list word way)))))))))

(defvar *scan-marks-wanted* t
  "Whether the scanned pictures read (SCAN-PICTURE-READ) have their marks as
large as a signature or a stamp found: NIL while a picture kept twice, whose
marks would be let go, is read.")

(defun pixels-key (grey width height colours)
  "A key for the pixels of a picture of WIDTH by HEIGHT whose grey levels are
GREY and colours COLOURS (their octets, or (OCTETS . CHANNELS), or NIL): its
size and the 64-bit FNV-1a hashes of both, the same for two pictures that
decode to the same pixels."
  (list width height (octets-hash grey)
        (and colours (octets-hash (if (consp colours) (car colours) colours)))))

(defun scan-picture-read (pdf revision mark page &key characters-only)
  "The scanned picture MARK draws on PAGE of REVISION (MARK-GREY), read
\(PICTURE-WORDS) as a SCAN-PICTURE, its characters each told its picture
and page; UNREAD, with no characters, when no words could be read from it;
NIL when it cannot be read, and why not, in words. A picture with bands of
darker paper (PAPER-BANDS) is read again with them lifted to the page's
paper (BANDS-LIFTED). That reading is the one kept, its words, characters,
tilt and ink. So the words and characters of such a band, read near or
under the page's level of ink as they are, are read as the rest. They are
set beside one another and the rest and, its characters, searched for
copies on one scale. But how far the blank paper strays, which the lifting
would stretch, is kept from the picture as it is. A picture in colours
gains the characters of its faint coloured ink (COLOURED-GLYPHS). On a picture
kept as a JPEG decoded as it was saved, each character keeps the JPEG's
blocks round it (JPEG-CUT-OF). With CHARACTERS-ONLY, its characters alone are
read, for one who sets them side by side: its size, tilt, characters and how
many its ink holds, none of the measures of the page."
  (multiple-value-bind (grey width height colours) (mark-grey pdf revision mark)
    (if (null grey)
        ;; the second value says why it was not read
        (values nil width)
        (multiple-value-bind (level skipped counts) (page-level grey width height)
          (let* ((reading (picture-words grey width height level skipped counts))
                 (words (and reading (picture-reading-words reading)))
                 (tilt (and reading (picture-reading-tilt reading)))
                 (glyphs (and reading (picture-reading-glyphs reading)))
                 (paper (and reading (picture-reading-paper reading)))
                 (paper-grain (and reading (picture-reading-paper-grain reading)))
                 (ruled (and reading (picture-reading-ruled reading)))
                 (rules (and reading (picture-reading-rules reading)))
                 (ink (and reading (picture-reading-ink reading)))
                 (tall-bands (and reading (picture-reading-tall-bands reading))))
            (if words
                (let* ((bands (paper-bands grey width height tilt words))
                       (lifted (bands-lifted grey width height tilt bands))
                       (read grey))
                  ;; the words of a band of darker paper, read near or under the page's level of ink as they
                  ;; are, read with its paper lifted to the page's, and the page's words with them
                  (when lifted
                    (multiple-value-bind (level skipped counts) (page-level lifted width height)
                      (let ((again (picture-words lifted width height level skipped counts)))
                        (when (and again (picture-reading-words again))
                          (setf words (picture-reading-words again) read lifted tilt (picture-reading-tilt again)
                                glyphs (picture-reading-glyphs again) rules (picture-reading-rules again)
                                ink (picture-reading-ink again) tall-bands (picture-reading-tall-bands again))))))
                  (dolist (band bands)
                    (setf (paper-band-words band)
                          (count-if (lambda (w) (<= (paper-band-top band) (* 1/2 (+ (word-box-y0 w) (word-box-y1 w)))
                                                    (paper-band-bottom band)))
                                    (remove-if #'word-box-lone words))))
                  (when colours
                    ;; a mark too faint to be letters in a coloured ink is read by its darkest colour instead
                    (let* ((faint (remove-if-not (lambda (g) (word-box-faint (glyph-word g))) glyphs))
                           (plain (set-difference glyphs faint))
                           (coloured (coloured-glyphs grey colours width height level skipped counts plain)))
                      (setf glyphs (append plain coloured (glyphs-outside faint coloured)))))
                  (dolist (g glyphs)
                    (setf (glyph-picture g) (mark-object mark) (glyph-page g) (page-index page))
                    (when colours
                      ;; a mark too faint to be letters has its ink darker than its own level, not the page's
                      (setf (glyph-colour g) (ink-colour grey width
                                                         (if (word-box-faint (glyph-word g))
                                                             (car (glyph-ink-level g (glyph-box-height g)))
                                                             level)
                                                         colours g)
                            (glyph-channels g) (channel-cuts colours width g))))
                  (when characters-only
                    (let ((middle (median-of (mapcar #'glyph-ink glyphs))))
                      (return-from scan-picture-read
                        (make-scan-picture :page page :mark mark :width width :height height :tilt tilt
                                           :glyphs glyphs :ink ink :rules rules
                                           :characters (and middle (plusp middle) (round ink middle))))))
                  ;; on a picture kept as a JPEG, each character keeps the blocks round it, to be set beside what
                  ;; a save with the JPEG's steps makes of another laid over it
                  (let ((steps (and (null (mark-strips mark)) (picture-jpeg-p pdf revision (mark-object mark))
                                    (let ((table (picture-jpeg-table pdf revision (mark-object mark))))
                                      (and table (jpeg-corner-steps grey width height colours table))))))
                    (when steps
                      (dolist (g glyphs) (setf (glyph-jpeg-cut g) (jpeg-cut-of grey width height g steps)))))
                  (let ((middle (median-of (mapcar #'glyph-ink glyphs)))
                        (detail (picture-detail read width height words
                                                :one-bit (picture-one-bit-p pdf revision (mark-object mark))))
                        (once (picture-once-jpeg pdf revision mark grey width height colours)))
                    (marks-placed
                     (characters-judged
                      (make-scan-picture :page page :mark mark :width width :height height :tilt tilt
                                        :pixels-key (pixels-key grey width height colours)
                                        :odd (looks-kept (unlike-words words bands) detail)
                                        :glyphs glyphs :paper paper
                                        :paper-grain paper-grain :ruled ruled :rules rules
                                        :bands bands
                                        :ink ink :tall-bands tall-bands
                                        :characters (and middle (plusp middle) (round ink middle))
                                        :detail detail
                                        :once-jpeg once
                                        :traces (local-traces pdf revision mark page grey width height
                                                              colours once words level)
                                        :grid (scan-generator-grid pdf revision mark grey width height once)
                                        :copied (scan-copied-paper pdf revision mark grey width height words tilt
                                                                   level)
                                        :layer (handler-case (scan-layer (marks-of pdf revision page) mark grey width
                                                                         height level counts words tilt)
                                                 (error (e)
                                                   (make-layer-reading :unjudged (format nil "it could not be read: ~a"
                                                                                         e))))
                                        :marks (found-or-condition
                                                (lambda ()
                                                  (and *scan-marks-wanted*
                                                       (scan-ink-marks grey width height level words glyphs
                                                                       (or once (picture-lossy-p pdf revision
                                                                                                 mark)))))))))))
                ;; a picture of a page from which no words could be read: said so, not passed over
                (if characters-only
                    (make-scan-picture :page page :mark mark :width width :height height :unread t)
                    (let ((once (picture-once-jpeg pdf revision mark grey width height colours)))
                      (make-scan-picture :page page :mark mark :width width :height height :unread t
                                         :pixels-key (pixels-key grey width height colours)
                                         :rules (or rules 0) :ink (or ink 0) :tall-bands (or tall-bands 0)
                                         :detail (picture-detail grey width height '()
                                                                 :one-bit (picture-one-bit-p pdf revision
                                                                                             (mark-object mark)))
                                         :once-jpeg once
                                         :traces (list (rewritten-trace pdf revision mark page grey width height))
                                         :grid (scan-generator-grid pdf revision mark grey width height
                                                                    once))))))))))

(defun picture-once-jpeg (pdf revision mark grey width height colours)
  "For the picture MARK draws in REVISION of PDF, kept without loss but once
saved as a JPEG (JPEG-HISTORY), whose grey levels are GREY (WIDTH by HEIGHT)
and COLOURS its colours or NIL, the corner its grid of JPEG blocks begins
at, (COLUMN ROW); NIL for one kept as a JPEG or never saved as one."
  (and (not (picture-jpeg-p pdf revision (mark-object mark)))
       (multiple-value-bind (once mean sigmas corner) (jpeg-history grey width height colours)
         (declare (ignore mean sigmas))
         (and once corner))))

(defun ink-colour (grey width level colours glyph)
  "The colour of the core of GLYPH's ink: the mean of the darkest quarter of
its pixels darker than LEVEL in the picture whose grey levels are GREY
\(WIDTH wide) and whose COLOURS are (OCTETS . CHANNELS), as (RED GREEN
BLUE), each 0 to 255, alike in thin and bold type as a word's ink is
\(MEASURE-WORD); NIL for none. The darkest quarter is told by counting the
ink's greys, of those as dark as its lightest the first in reading order."
  (declare (type grey-pixels grey) (type fixnum width level))
  (destructuring-bind (octets . channels) colours
    (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum channels))
    (let ((counts (make-array 256 :element-type 'fixnum :initial-element 0)) (total 0))
      (declare (dynamic-extent counts) (type fixnum total))
      (loop for y from (glyph-y0 glyph) below (glyph-y1 glyph)
            do (loop for x from (glyph-x0 glyph) below (glyph-x1 glyph)
                     for g = (aref grey (+ (* y width) x))
                     when (< g level) do (incf (aref counts g)) (incf total)))
      (when (plusp total)
        (let* ((n (max 1 (floor total 4)))
               (last (counted-level counts n))
               (left (- n (loop for g below last sum (aref counts g))))
               (r 0) (g 0) (b 0))
          (declare (type fixnum n last left r g b))
          ;; every pixel darker than the quarter's lightest grey, and as many as are wanted of that grey
          (loop for y from (glyph-y0 glyph) below (glyph-y1 glyph)
                do (loop for x from (glyph-x0 glyph) below (glyph-x1 glyph)
                         for at = (+ (* y width) x)
                         for level-at = (aref grey at)
                         when (or (< level-at last) (and (= level-at last) (plusp left)))
                           do (when (= level-at last) (decf left))
                              (let ((c (* at channels)))
                                (incf r (aref octets c)) (incf g (aref octets (+ c 1)))
                                (incf b (aref octets (+ c 2))))))
          (list (round r n) (round g n) (round b n)))))))

(defun channel-cuts (colours width glyph)
  "The red, green and blue of the places of GLYPH's pixels in the picture,
WIDTH wide, whose COLOURS are (OCTETS . CHANNELS), as a list of three cuts
laid as GLYPH-PIXELS is; NIL when all three are the same as the pixels' grey
levels there, as on a grey page kept in colours, which is told before any
cut is made."
  (destructuring-bind (octets . channels) colours
    (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum channels))
    (let* ((pixels (glyph-pixels glyph)) (across (glyph-width glyph)) (down (floor (length pixels) across))
           (left (- (glyph-x0 glyph) 2)) (top (- (glyph-y0 glyph) 2)))
      (declare (type grey-pixels pixels) (type fixnum across down left top))
      (flet ((each (fn)
               ;; FN called with each place's octet in COLOURS, its channel and its index in the cuts
               (dotimes (j down)
                 (dotimes (i across)
                   (let ((at (* channels (+ (* (+ top j) width) left i))) (k (+ (* j across) i)))
                     (dotimes (c 3) (funcall fn (aref octets (+ at c)) c k)))))))
        (declare (dynamic-extent #'each))
        (block same
          (each (lambda (v c k) (declare (ignore c)) (unless (= v (aref pixels k)) (return-from same))))
          (return-from channel-cuts nil))
        (let ((cuts (loop repeat 3 collect (make-array (length pixels) :element-type '(unsigned-byte 8)))))
          (each (lambda (v c k) (setf (aref (nth c cuts) k) v)))
          cuts)))))

(defun glyph-ink-colour (glyph)
  "The colour of GLYPH's ink, (RED GREEN BLUE) each 0 to 255: as measured
on a picture in colours (GLYPH-COLOUR), else the grey of the core of its
word's strokes."
  (or (glyph-colour glyph)
      (and (glyph-word glyph) (let ((k (round (word-box-ink (glyph-word glyph))))) (list k k k)))))

(defun characters-kept (scan counted)
  "How many characters the scanned pictures read so far keep, COUNTED
before SCAN, once SCAN's are counted too: SCAN's characters let go when
they would take them past *SCAN-CHARACTERS-IN-ALL*. As a second value, true
when they were let go."
  (let ((now (+ counted (length (scan-picture-glyphs scan)))))
    (if (> now *scan-characters-in-all*)
        (progn (setf (scan-picture-glyphs scan) '()) (values now t))
        (values now nil))))

(defun marks-kept (scan counted)
  "How many pixels the marks of the scanned pictures read so far keep, COUNTED
before SCAN, once SCAN's are counted too: SCAN's marks let go when they would
take them past *MARKS-PIXELS-IN-ALL*, its marks then :LET-GO."
  (let ((now (+ counted (let ((marks (scan-picture-marks scan)))
                          (if (listp marks) (loop for m in marks sum (length (ink-mark-pixels m))) 0)))))
    (if (> now *marks-pixels-in-all*)
        (progn (setf (scan-picture-marks scan) :let-go) counted)
        now)))

(defun marks-placed (scan)
  "SCAN, a SCAN-PICTURE, with each of its marks (SCAN-PICTURE-MARKS) told it is
on SCAN."
  (when (listp (scan-picture-marks scan))
    (dolist (m (scan-picture-marks scan)) (setf (ink-mark-scan m) scan)))
  scan)

(defparameter *picture-drawn-by*
  '("/Width" "/Height" "/BitsPerComponent" "/ColorSpace" "/Filter" "/DecodeParms" "/Decode" "/ImageMask")
  "The keys of a picture's dictionary that, with its octets, make the pixels
it is read as (PICTURE-GREY): two pictures alike in these and in their
octets are read the same.")

(defparameter *drawn-by-most-parts* 10000
  "The most parts (numbers, names, strings and the pairs holding them) the
entries saying how a picture is drawn may make with their references
followed; a picture whose entries make more is told apart from every other.")

(defun drawn-by (pdf revision number dict)
  "The entries of DICT, the dictionary of the picture object NUMBER of
REVISION, that say how it is drawn (*PICTURE-DRAWN-BY*), every reference
within them followed six deep at most: an object with a stream given as
\(:STREAM HASH COUNT VALUE), the hash and count of its octets as
PICTURE-OCTETS gives them, so that a palette or a mask kept as a stream is
told by its octets. Each object is followed once; past six references, or
past *DRAWN-BY-MOST-PARTS* parts, (:OBJECT NUMBER), which no other picture
shares."
  (let ((followed (make-hash-table)) (left *drawn-by-most-parts*))
    (labels ((give-up ()
               (return-from drawn-by (list (cons :object number))))
             (object-value (n depth)
               (multiple-value-bind (kept found) (gethash n followed)
                 (if found
                     (progn (when (minusp (decf left (cdr kept))) (give-up)) (car kept))
                     (let* ((before left)
                            (object (revision-object pdf revision n))
                            (value (cond ((null object) nil)
                                         ((pdf-indirect-get object :stream-start)
                                          (cons :stream (append (nth-value 1 (picture-octets pdf revision n nil))
                                                                (list (walk (pdf-indirect-get object :value)
                                                                            (1- depth))))))
                                         (t (walk (pdf-indirect-get object :value) (1- depth))))))
                       (setf (gethash n followed) (cons value (- before left)))
                       value))))
             (walk (value depth)
               (when (or (minusp depth) (minusp (decf left)))
                 (give-up))
               (cond ((pdf-ref-p value) (object-value (second value) depth))
                     ((consp value) (cons (walk (car value) depth) (walk (cdr value) depth)))
                     (t value))))
      (loop for key in *picture-drawn-by* collect (cons key (walk (pdf-get dict key) 6))))))

(defun picture-octets (pdf revision number &optional (drawn t))
  "Where the stream of the picture object NUMBER of REVISION lies in the
file, undecoded, as (START . END), and a key for what it draws, the same
for pictures that draw the same. The key is the 64-bit FNV-1a hash and the
count of its octets, and with DRAWN the entries of its dictionary that say
how they are drawn (DRAWN-BY). So the same octets with another palette, mask
or decoding are told apart. It is NIL for none."
  (let ((object (revision-object pdf revision number)))
    (when (and object (pdf-indirect-get object :stream-start))
      (let ((start (pdf-indirect-get object :stream-start)) (end (pdf-indirect-get object :stream-end)))
        (values (cons start end)
                (list* (octets-hash (pdf-octets pdf) :start start :end end) (- end start)
                       (and drawn (drawn-by pdf revision number (pdf-indirect-get object :value)))))))))

(defparameter *near-twin-share* 0.8
  "The share of a scanned picture's characters that must lie where the
characters of a picture read before it lie, their pixels nearly the same
\(NEAR-TWIN), for it to be taken as that page shown again.")

(defun boxes-within-p (apart ax0 ay0 ax1 ay1 bx0 by0 bx1 by1)
  "True when the boxes AX0 AY0 AX1 AY1 and BX0 BY0 BX1 BY1 lie at the same place
within APART pixels, each side of one APART pixels or less from the same side
of the other."
  (and (<= (abs (- ax0 bx0)) apart) (<= (abs (- ay0 by0)) apart)
       (<= (abs (- ax1 bx1)) apart) (<= (abs (- ay1 by1)) apart)))

(defun cuts-nearly-same-p (pa ax ay aw pb bx by bw &optional skip)
  "True when two cuts of grey levels of pictures of one size are nearly the
same where they meet: PA, AW pixels wide, its first pixel at AX AY in its
picture, and PB, BW wide, at BX BY. Over where they meet three pixels in four
or more are within a grey level of each other and at most one in twenty
differs by more than 12. SKIP, when given, is called with a pixel's place X Y
in the picture and its grey in PA and in PB, and the pixels it is true for are
not counted. A page decoded by another program, or kept again without loss,
keeps its pixels so; two scans of a page set them apart in the grain of their
ink, which moves most pixels by more than a level, and where the scanner's
pixels fall. NIL when they do not meet, or when SKIP leaves none. The time
grows with the pixels where they meet."
  (declare (type grey-pixels pa pb) (type fixnum ax ay aw bx by bw) (type (or null function) skip))
  (let ((x0 (max ax bx)) (y0 (max ay by))
        (x1 (min (+ ax aw) (+ bx bw)))
        (y1 (min (+ ay (floor (length pa) aw)) (+ by (floor (length pb) bw))))
        (n 0) (far 0) (near 0))
    (declare (type fixnum x0 y0 x1 y1 n far near))
    (loop for y from y0 below y1
          do (loop for x from x0 below x1
                   do (let ((ga (aref pa (+ (* (- y ay) aw) (- x ax))))
                            (gb (aref pb (+ (* (- y by) bw) (- x bx)))))
                        (unless (and skip (funcall skip x y ga gb))
                          (let ((d (abs (- ga gb))))
                            (incf n) (when (<= d 1) (incf near)) (when (> d 12) (incf far)))))))
    (and (plusp n) (>= (* 4 near) (* 3 n)) (<= (* 20 far) n))))

(defun glyphs-nearly-same-p (a b)
  "True when the characters A and B, of two pictures of one size, lie at the
same place within a pixel (BOXES-WITHIN-P) and their pixels there are nearly
the same (CUTS-NEARLY-SAME-P)."
  (and (boxes-within-p 1 (glyph-x0 a) (glyph-y0 a) (glyph-x1 a) (glyph-y1 a)
                       (glyph-x0 b) (glyph-y0 b) (glyph-x1 b) (glyph-y1 b))
       (cuts-nearly-same-p (glyph-pixels a) (- (glyph-x0 a) 2) (- (glyph-y0 a) 2) (glyph-width a)
                           (glyph-pixels b) (- (glyph-x0 b) 2) (- (glyph-y0 b) 2) (glyph-width b))))

(defun mark-ink-outside (mark x0 y0 x1 y1)
  "How many pixels of the ink of MARK (an INK-MARK) lie outside the box X0 Y0
X1 Y1 of its picture. The time grows with the pixels of MARK."
  (let* ((pixels (ink-mark-pixels mark)) (across (ink-mark-across mark)) (level (ink-mark-level mark))
         (left (- (ink-mark-x0 mark) *mark-margin*)) (top (- (ink-mark-y0 mark) *mark-margin*)) (out 0))
    (declare (type grey-pixels pixels) (type fixnum across level left top out))
    (dotimes (k (length pixels) out)
      (when (< (aref pixels k) level)
        (multiple-value-bind (j i) (floor k across)
          (let ((x (+ left i)) (y (+ top j)))
            (unless (and (<= x0 x) (< x x1) (<= y0 y) (< y y1))
              (incf out))))))))

(defun sheet-ink-at-p (sheet x y)
  "True when the cell of SHEET (a PAGE-INK, or NIL) holding the pixel X Y of its
picture has ink in it."
  (and sheet (< -1 x (page-ink-width sheet)) (< -1 y (page-ink-height sheet))
       (plusp (aref (page-ink-cells sheet)
                    (+ (* (floor y (page-ink-cell sheet)) (page-ink-across sheet)) (floor x (page-ink-cell sheet)))))))

(defun marks-nearly-same-p (a b)
  "True when the mark A (an INK-MARK) of a page shown again lies where the mark
B of the first page lies and is nearly the same. Their boxes are within a cell
\(*MARK-CELL*) on every side, or more than half the smaller box lies within
the other: a faint tail, a dot or a neighbour joined to a mark on one of the
two moves its box. Their pixels are nearly the same where the two cuts meet
\(CUTS-NEARLY-SAME-P), leaving out a pixel white (255) in one, which may be
the ink of another mark made white there, when the other has ink there and the
page of the white one has ink about it (PAGE-INK). And no more than one
fiftieth of A's ink lies outside B's cut, so that a stroke added to a mark is
not passed over. The time grows with the pixels of the two."
  (let* ((m *mark-margin*)
         (ax0 (ink-mark-x0 a)) (ay0 (ink-mark-y0 a)) (ax1 (ink-mark-x1 a)) (ay1 (ink-mark-y1 a))
         (bx0 (ink-mark-x0 b)) (by0 (ink-mark-y0 b)) (bx1 (ink-mark-x1 b)) (by1 (ink-mark-y1 b))
         (shared (* (max 0 (- (min ax1 bx1) (max ax0 bx0))) (max 0 (- (min ay1 by1) (max ay0 by0))))))
    (and (or (boxes-within-p *mark-cell* ax0 ay0 ax1 ay1 bx0 by0 bx1 by1)
             (> (* 2 shared) (min (* (- ax1 ax0) (- ay1 ay0)) (* (- bx1 bx0) (- by1 by0)))))
         (<= (* 50 (mark-ink-outside a (- bx0 m) (- by0 m) (+ bx1 m) (+ by1 m))) (ink-mark-ink a))
         (let ((level-a (ink-mark-level a)) (level-b (ink-mark-level b))
               (sheet-a (ink-mark-sheet a)) (sheet-b (ink-mark-sheet b)))
           (cuts-nearly-same-p (ink-mark-pixels a) (- ax0 m) (- ay0 m) (ink-mark-across a)
                               (ink-mark-pixels b) (- bx0 m) (- by0 m) (ink-mark-across b)
                               (lambda (x y ga gb)
                                 (or (and (= ga 255) (< gb level-b) (sheet-ink-at-p sheet-a x y))
                                     (and (= gb 255) (< ga level-a) (sheet-ink-at-p sheet-b x y)))))))))

(defun marks-not-shown-before (scan earlier)
  "The marks as large as a signature or a stamp of SCAN, a page showing the
page of EARLIER again (NEAR-TWIN), that no mark of EARLIER lies at nearly the
same (MARKS-NEARLY-SAME-P): marks laid on, moved or changed on one of the
two. NIL when the marks of either were not kept. The time grows with the
product of their counts."
  (let ((own (scan-picture-marks scan)) (theirs (scan-picture-marks earlier)))
    (and (listp own) (listp theirs)
         (remove-if (lambda (m) (some (lambda (e) (marks-nearly-same-p m e)) theirs)) own))))

(declaim (inline corner-key))
(defun corner-key (x y)
  "The place X Y of a picture's pixels as one whole number, a key of an EQL
table that makes nothing to look up."
  (+ (ash y 32) x))

(defun near-twin (scan earlier places)
  "Whether SCAN shows the page of EARLIER, a scanned picture of its size read
before it, again with its pixels a little changed (decoded by another
program, saved again, a mark added in a margin), as two values: true when
*NEAR-TWIN-SHARE* of SCAN's characters or more lie where one of EARLIER's
lies, their pixels nearly the same (GLYPHS-NEARLY-SAME-P), and then the
boxes (X0 Y0 X1 Y1) of the rest. PLACES is EARLIER's characters by the
place of their box's corner. A picture of fewer than 20 characters is no
twin, and the first 50 tell most pictures apart, so that a page is not set
beside every other at length."
  (let ((glyphs (scan-picture-glyphs scan)) (same 0) (differs '()) (tried 0))
    (declare (type fixnum same tried))
    (when (and (>= (length glyphs) 20)
               (= (scan-picture-width scan) (scan-picture-width earlier))
               (= (scan-picture-height scan) (scan-picture-height earlier)))
      (dolist (g glyphs)
        (incf tried)
        (if (loop for dy from -1 to 1
                    thereis (loop for dx from -1 to 1
                                  thereis (some (lambda (e) (glyphs-nearly-same-p g e))
                                                (gethash (corner-key (+ (glyph-x0 g) dx) (+ (glyph-y0 g) dy)) places))))
            (incf same)
            (push (list (glyph-x0 g) (glyph-y0 g) (glyph-x1 g) (glyph-y1 g)) differs))
        (when (and (= tried 50) (< same 25)) (return)))
      (when (>= same (* *near-twin-share* tried))
        (values t (nreverse differs))))))

(defun scan-pictures (pdf revision)
  "The scanned pictures of the pages of REVISION (SCAN-MARKS), each read once
however many pages draw it, as SCAN-PICTUREs (SCAN-PICTURE-READS). A picture
kept twice in the file, its stream the same octet for octet as one read already
and drawn alike (its size, colours, palette and decoding the same,
PICTURE-OCTETS), is read with its characters and marks left out, its TWIN that
one; a picture joined from strips is so when each of its strips is. So is a
picture kept otherwise (packed by another filter, say) that decodes to the same
pixels as one read already (PIXELS-KEY), and so is one that shows the page of
one read already again with its pixels a little changed (NEAR-TWIN), its
characters unlike that one's at their place told in its NEAR, and only its
marks unlike that one's kept (MARKS-NOT-SHOWN-BEFORE). A document showing one
picture twice would otherwise make every character of it a copy, and leave its
prints too alike to be judged. One that cannot be read is left out, and given
as a second value, each (PAGE MARK WHY), WHY in words. The characters of those
past *SCAN-CHARACTERS-IN-ALL* are not kept, nor the marks of those past
*MARKS-PIXELS-IN-ALL* (MARKS-KEPT)."
  (let ((out '()) (not-read '()) (characters 0) (pixels 0) (kept (make-hash-table :test 'equal))
        (decoded (make-hash-table :test 'equal)) (corners (make-hash-table :test 'eq))
        (octets (pdf-octets pdf))
        (*trace-scratch* (list nil)))
    (flet ((seen (m)
             ;; the places of M's octets, the key of what it draws, and the scan read before it of the same octets
             (let* ((found (mapcar (lambda (n) (multiple-value-list (picture-octets pdf revision n))) (mark-objects m)))
                    (places (mapcar #'first found))
                    (key (mapcar #'second found)))
               (values places key
                       (and (every #'identity places)
                            (cdr (find-if (lambda (seen)
                                            (every (lambda (a b)
                                                     (not (mismatch octets octets :start1 (car a) :end1 (cdr a)
                                                                                  :start2 (car b) :end2 (cdr b))))
                                                   (car seen) places))
                                          (gethash key kept))))))))
      (loop for (picture page) in (scan-marks pdf revision)
            for picture-seen = (multiple-value-list (seen picture))
            do (job-check-stop)
               (loop for (scan m why) in (let ((*scan-marks-wanted* (not (third picture-seen))))
                                           (scan-picture-reads pdf revision picture page))
                     do (if (null scan)
                            (push (list page m why) not-read)
                            ;; the picture's own octets hashed once, when it is read as one piece
                            (multiple-value-bind (places key twin)
                                (if (eq m picture) (values-list picture-seen) (seen m))
                              (unless twin
                                (setf twin (gethash (scan-picture-pixels-key scan) decoded)))
                              (unless twin
                                (dolist (earlier out)
                                  (unless (scan-picture-twin earlier)
                                    (multiple-value-bind (near differs)
                                        (near-twin scan earlier
                                                   (or (gethash earlier corners)
                                                       (setf (gethash earlier corners)
                                                             (let ((table (make-hash-table)))
                                                               (dolist (g (scan-picture-glyphs earlier) table)
                                                                 (push g (gethash (corner-key (glyph-x0 g) (glyph-y0 g))
                                                                                  table)))))))
                                      (when near
                                        (setf twin earlier
                                              (scan-picture-near scan) (list (length (scan-picture-glyphs scan))
                                                                             differs
                                                                             (marks-not-shown-before scan earlier)))
                                        (return))))))
                              (if twin
                                  (setf (scan-picture-twin scan) twin (scan-picture-glyphs scan) '()
                                        (scan-picture-marks scan) (third (scan-picture-near scan)))
                                  (progn
                                    (setf (gethash (scan-picture-pixels-key scan) decoded) scan)
                                    (when (every #'identity places)
                                      (push (cons places scan) (gethash key kept)))))
                              (setf characters (characters-kept scan characters)
                                    pixels (marks-kept scan pixels))
                              (push scan out))))))
    (values (nreverse out) (nreverse not-read))))

(defun scan-picture-p (page mark)
  "True when MARK, a picture PAGE draws, covers 30% of the page or more, as a scan of it does."
  (and (eq (mark-kind mark) :image) (mark-object mark)
       (>= (* (mark-width mark) (mark-height mark))
           (* 0.3
              (- (third (page-media page)) (first (page-media page)))
              (- (fourth (page-media page)) (second (page-media page)))))))

;;; A scanner may keep a page as many narrow pictures, strips drawn one under
;;; the next, each too small to be taken for a scan. They are joined into one
;;; picture of the page before it is read.

(defparameter *strip-window-most* 64
  "The most pictures of one kind looked at for the strip that comes next under
another (JOINED-STRIPS); a run of strips with more at its foot is not joined.")

(defparameter *strips-decoded-most* 128
  "The most strips kept as JPEGs or JPEG 2000s joined into one picture, each
turned into pixels in the sandbox on its own; a run of more is not joined.")

(defstruct (strip-kind (:type list) (:constructor nil) (:copier nil) (:predicate nil))
  "What STRIP-KIND gives of a picture, the list (WIDTH DEPTH STENCIL SPACE
FILTERS DECODE SOFT-MASK MASK FLIPPED-ACROSS FLIPPED-DOWN), read by name."
  width depth stencil space filters decode soft-mask mask flipped-across flipped-down)

(defun strip-kind (pdf revision mark)
  "What the picture MARK draws must share with another for the two to be strips
of one scan (JOINED-STRIPS), as two values: a list of its width in pixels, its
depth, whether it is a stencil, its colour space and palette, its filters, its
decoding (/Decode), whether it has a soft mask, its mask, and whether it is
drawn flipped across and down; and its height in pixels. NIL for a picture whose
dictionary gives no size, or drawn turned."
  (let* ((object (revision-object pdf revision (mark-object mark)))
         (dict (and object (pdf-indirect-get object :value)))
         (width (and (pdf-dictionary-p dict) (deref pdf revision (pdf-get dict "/Width"))))
         (height (and width (deref pdf revision (pdf-get dict "/Height")))))
    (destructuring-bind (&optional (a 1) (b 0) (c 0) (d 1)) (mark-matrix mark)
      (when (and (integerp width) (integerp height) (plusp width) (plusp height)
                 (<= (max (abs b) (abs c)) (* 1/1000 (max (abs a) (abs d)))) (/= a 0) (/= d 0))
        (let ((filter (deref pdf revision (pdf-get dict "/Filter")))
              (mask (pdf-get dict "/Mask")))
          (values (list width (deref pdf revision (pdf-get dict "/BitsPerComponent"))
                        (pdf-true-p (pdf-get dict "/ImageMask"))
                        (multiple-value-bind (kind table)
                            (colour-space-of pdf revision (pdf-get dict "/ColorSpace")
                                             :holders (list (mark-object mark)))
                          (list kind table))
                        (if (consp filter) (pdf-array-items filter) (list filter))
                        (deref pdf revision (pdf-get dict "/Decode"))
                        (and (pdf-get dict "/SMask") t)
                        (if (pdf-ref-p mask) :picture (deref pdf revision mask))
                        (minusp a) (minusp d))
                  height))))))

(defun strip-run (sorted shapes used doubled top)
  "The run of strips that begins at the picture TOP, as two values: their marks,
top first on the page; and why they are not to be joined, in words, or NIL.
SORTED is the pictures of TOP's kind, highest tops first, SHAPES each picture's
\(KIND . HEIGHT), USED the pictures in a run already, DOUBLED those drawn in the
box of another of their kind with other octets. Each strip's top lies at the
foot of the strip above within half a pixel, the gaps and overlaps of the run so
far adding up to no more than that, its sides where TOP's are within half a
pixel, and its rows as high on the page as the run's so far within 1%. A picture
of the kind within four rows of where the next strip should be, that meets it no
closer, is taken into the run all the same, and the run is not to be joined: so
a page whose strips do not line up is named, not passed over. So is a run
holding a picture of DOUBLED or a strip clipped in part, or one at whose foot
two pictures meet, one drawn over the other, or more than *STRIP-WINDOW-MOST*
pictures stand."
  (destructuring-bind (kind . height) (gethash top shapes)
    (let* ((column (/ (mark-width top) (first kind)))
           (rows height) (drift 0) (upper top) (run (list top)) (in-run (make-hash-table :test 'eq))
           (why (and (gethash top doubled)
                     (concatenate 'string "2 pictures of other octets are drawn in the box of its strip 1, so which "
                                  "the page shows cannot be told"))))
      (setf (gethash top in-run) t)
      (when (eq (mark-clipped top) t)
        (setf why (or why "its strip 1 reaches past what it is clipped to, so only a part of it shows")))
      (loop
        (job-check-stop)
        (let* ((row (/ (- (mark-y1 top) (mark-y0 upper) drift) rows))
               (foot (mark-y0 upper))
               (start (bisect (middle 0 (length sorted)) (> (mark-y1 (aref sorted middle)) (+ foot (* 4 row)))))
               (meeting '()) (near nil))
          (loop for k from start below (length sorted)
                for lower = (aref sorted k)
                for looked from 1
                while (>= (mark-y1 lower) (- foot (* 4 row)))
                do (when (> looked *strip-window-most*)
                     (setf why (or why (format nil "more than ~d pictures stand at the foot of its strip ~d"
                                               *strip-window-most* (length run))))
                     (return))
                   (unless (or (gethash lower used) (gethash lower in-run))
                     (let* ((gap (- foot (mark-y1 lower)))
                            (lower-row (/ (mark-height lower) (cdr (gethash lower shapes))))
                            (sides (max (abs (- (mark-x0 lower) (mark-x0 top)))
                                        (abs (- (mark-x1 lower) (mark-x1 top))))))
                       (cond ((and (<= (abs gap) (/ row 2)) (<= (abs (+ drift gap)) (/ row 2)) (<= sides (/ column 2))
                                   (<= (abs (- row lower-row)) (/ row 100)))
                              (push lower meeting))
                             ((and (null near) (<= sides (* 4 column)) (<= (abs (- row lower-row)) (/ row 10)))
                              (setf near (cons lower gap)))))))
          (let ((next (or (car (last meeting)) (car near))))
            (when (null next) (return (values (reverse run) why)))
            (cond ((rest meeting)
                   (setf why (or why (format nil "~d pictures meet the foot of its strip ~d, one drawn over another, ~
                                                  so which the page shows cannot be told"
                                             (length meeting) (length run)))))
                  ((null meeting)
                   (setf why (or why (format nil "its strip ~d lies ~,2f points from where the strips above it end"
                                             (1+ (length run)) (abs (+ drift (cdr near))))))))
            (when (eq (mark-clipped next) t)
              (setf why (or why (format nil "its strip ~d reaches past what it is clipped to, so only a part of it ~
                                             shows" (1+ (length run))))))
            (when (gethash next doubled)
              (setf why (or why (format nil "2 pictures of other octets are drawn in the box of its strip ~d, so ~
                                             which the page shows cannot be told" (1+ (length run))))))
            (incf drift (- foot (mark-y1 next)))
            (incf rows (cdr (gethash next shapes)))
            (setf upper next (gethash next in-run) t)
            (push next run)))))))

(defun strips-refusal (kind heights)
  "Why strips of KIND (STRIP-KIND), HEIGHTS rows high each in the order of
the joined picture's rows, are not to be joined though they run together,
in words; NIL when they are to be. They are not when they would have more
pixels together than *PALIMPSEST-SCAN-PIXELS* allows; when they are JPEGs
or JPEG 2000s, more than *STRIPS-DECODED-MOST* of them; or when they are
JPEGs and a strip but the last is not a whole number of blocks of 8 rows
high, so that their blocks lie on no one grid."
  (let ((total (reduce #'+ heights)) (filters (fifth kind)) (count (length heights)))
    (cond ((> (* (first kind) total) *palimpsest-scan-pixels*)
           (format nil "~:d pixels together, more than *palimpsest-scan-pixels* allows" (* (first kind) total)))
          ((and (some #'lossy-filter-p filters)
                (> count *strips-decoded-most*))
           (format nil "more of them than the ~d JPEG strips a page is turned into pixels for" *strips-decoded-most*))
          ((and (some #'jpeg-filter-p filters) (some (lambda (h) (plusp (mod h 8))) (butlast heights)))
           (concatenate 'string "JPEGs whose blocks of 8 by 8 pixels lie on no one grid, a strip but the last not "
                        "a whole number of 8 rows high")))))

(defun picture-identity (pdf revision number &optional (drawn t))
  "What the picture object NUMBER of REVISION of PDF draws, the same for
pictures that draw the same in one file or several: the SHA-256 of its
stream's octets as the file keeps them, followed with DRAWN by the entries
of its dictionary that say how they are drawn (PICTURE-OCTETS, DRAWN-BY).
NIL for none."
  (multiple-value-bind (place key) (picture-octets pdf revision number drawn)
    (and place (cons (octets-sha256 (pdf-octets pdf) :start (car place) :end (cdr place)) (cddr key)))))

(defun same-picture-octets-p (pdf revision a b)
  "True when the pictures the marks A and B draw are kept as the same octets
in the file: the same object, or streams the same octet for octet
\(PICTURE-IDENTITY)."
  (or (eql (mark-object a) (mark-object b))
      (let ((pa (picture-identity pdf revision (mark-object a) nil)))
        (and pa (equal pa (picture-identity pdf revision (mark-object b) nil))))))

(defun joined-strips (pdf revision pictures)
  "PICTURES, the marks of the pictures a page draws in the order drawn, with
each run of strips joined into one picture: pictures of one kind (STRIP-KIND)
drawn one under the next (STRIP-RUN), none hidden in a layer that is off,
clipped away wholly or drawn wholly transparent. Of pictures of one kind drawn
in the same box, the last drawn, the one the page shows, is the one taken; when
any of their octets differ, the run is not to be joined, nor is a run holding a
strip clipped in part. The picture made of a run is a mark covering all of its
strips, its STRIPS those strips in the order of its rows: bottom first on the
page for strips drawn flipped down, so that it reads as one picture drawn so
would. A run that is not to be joined (STRIP-RUN, STRIPS-REFUSAL) is made so
too, with REFUSED saying why. Such a mark stands where its first strip drawn
stood among PICTURES; a picture of a run of one stays as it was."
  (let ((shapes (make-hash-table :test 'eq)) (boxes (make-hash-table :test 'equalp))
        (kinds (make-hash-table :test 'equalp)) (used (make-hash-table :test 'eq))
        (joined (make-hash-table :test 'eq)) (doubled (make-hash-table :test 'eq)) (looked 0))
    (dolist (m pictures)
      (when (zerop (mod (incf looked) 256)) (job-check-stop))
      (multiple-value-bind (kind height) (and (not (mark-hidden m)) (not (eq (mark-clipped m) :whole))
                                              (plusp (mark-alpha m)) (strip-kind pdf revision m))
        (when kind
          (let* ((key (list kind (round (mark-x0 m) 1/1000) (round (mark-y0 m) 1/1000) (round (mark-x1 m) 1/1000)
                            (round (mark-y1 m) 1/1000)))
                 (before (gethash key boxes)))
            (when (and before (or (gethash before doubled) (not (same-picture-octets-p pdf revision before m))))
              (setf (gethash m doubled) t))
            (setf (gethash m shapes) (cons kind height) (gethash key boxes) m)))))
    (loop for m being the hash-values of boxes do (push m (gethash (car (gethash m shapes)) kinds)))
    (loop for kind being the hash-keys of kinds using (hash-value marks)
          do (let ((sorted (coerce (sort marks #'> :key #'mark-y1) 'vector)))
               (loop for top across sorted
                     unless (gethash top used)
                       do (when (zerop (mod (incf looked) 64)) (job-check-stop))
                          (multiple-value-bind (run why) (strip-run sorted shapes used doubled top)
                            (dolist (s run) (setf (gethash s used) t))
                            (when (rest run)
                              ;; a kind drawn flipped down has its strips the other way up
                              (let* ((ordered (if (strip-kind-flipped-down kind) (reverse run) run))
                                     (heights (mapcar (lambda (s) (cdr (gethash s shapes))) ordered))
                                     (mark (copy-structure (first ordered))))
                                (setf (mark-x0 mark) (reduce #'min run :key #'mark-x0)
                                      (mark-x1 mark) (reduce #'max run :key #'mark-x1)
                                      (mark-y0 mark) (reduce #'min run :key #'mark-y0)
                                      (mark-y1 mark) (reduce #'max run :key #'mark-y1)
                                      (mark-strips mark) (loop for s in ordered for h in heights
                                                               for row = 0 then (+ row previous)
                                                               for previous = h
                                                               collect (list s row h))
                                      (mark-refused mark) (or why (strips-refusal kind heights)))
                                (dolist (s run) (setf (gethash s joined) mark))))))))
    (let ((placed (make-hash-table :test 'eq)))
      (loop for m in pictures
            for j = (gethash m joined)
            if (null j) collect m
            else unless (gethash j placed)
                   collect (setf (gethash j placed) j)))))

(defun scan-marks (pdf revision)
  "The scanned pictures of the pages of REVISION, as (MARK PAGE), each once
however many pages draw it (PICTURES-OF): those covering 30% of their page
or more (SCAN-PICTURE-P) once each page's strips are joined into one picture
\(JOINED-STRIPS), runs not to be joined among them, to be read strip by
strip (SCAN-PICTURE-READS). Worked out once for the revision."
  (kept-for-pdf (pdf :scan-marks revision)
    (pictures-of pdf revision :keep #'scan-picture-p :join (lambda (pictures) (joined-strips pdf revision pictures)))))

(defun mark-grey (pdf revision mark)
  "The grey levels of the picture MARK draws, as PICTURE-GREY gives them for
one picture. For a picture joined from strips (MARK-STRIPS), its strips'
rows one after another, in one picture; it is not read, NIL and why in
words, when a strip cannot be read, is not the size its dictionary gives or
is in colours where the others are not."
  (let ((strips (mark-strips mark)))
    (unless strips
      (return-from mark-grey (picture-grey pdf revision (mark-object mark))))
    (let* ((width (strip-kind-width (strip-kind pdf revision (first (first strips)))))
           (total (reduce #'+ strips :key #'third))
           (grey (make-array (* width total) :element-type '(unsigned-byte 8))) (colours nil))
      (loop for (s row height) in strips for k from 1
            do (job-check-stop)
               (multiple-value-bind (pixels across down own) (picture-grey pdf revision (mark-object s))
                 (flet ((refuse (why)
                          (return-from mark-grey
                            (values nil (format nil "its strip ~d (object ~d) ~a" k (mark-object s) why)))))
                   (cond ((null pixels) (refuse (format nil "cannot be read: ~a" across)))
                         ((or (/= across width) (/= down height))
                          (refuse (format nil "is ~d by ~d pixels, not ~d by ~d as it says" across down width height)))
                         ((and (> k 1) (not (eq (null own) (null colours))))
                          (refuse "is in colours where the strips before it are not, or the other way"))))
                 (replace grey pixels :start1 (* row width))
                 (when own
                   (unless colours
                     (setf colours (cons (make-array (* width total (cdr own)) :element-type '(unsigned-byte 8))
                                         (cdr own))))
                   (replace (car colours) (car own) :start1 (* row width (cdr own))))))
      (values grey width total colours))))

(defun scan-picture-reads (pdf revision mark page &key characters-only)
  "The scanned picture MARK draws on PAGE of REVISION read (SCAN-PICTURE-READ),
as a list of (SCAN MARK WHY), SCAN NIL and WHY in words for one not read. A
picture joined from strips that is not to be joined (MARK-REFUSED) or cannot
be read as one is read strip by strip instead, as pictures of their own: the
strips that each cover 30% of the page or more (SCAN-PICTURE-P). When none
does, the run is named as not read, and why. CHARACTERS-ONLY as
SCAN-PICTURE-READ takes it."
  (let ((why (mark-refused mark)))
    (when (or (null (mark-strips mark)) (null why))
      (multiple-value-bind (scan reason) (scan-picture-read pdf revision mark page :characters-only characters-only)
        (when (or scan (null (mark-strips mark)))
          (return-from scan-picture-reads (list (list scan mark reason))))
        (setf why reason)))
    (let ((alone (remove-if-not (lambda (s) (scan-picture-p page (first s))) (mark-strips mark))))
      (if alone
          (loop for (s) in alone
                collect (multiple-value-bind (scan reason)
                            (scan-picture-read pdf revision s page :characters-only characters-only)
                          (list scan s reason)))
          (list (list nil mark (format nil "its ~d strips were not joined, none covering 30% of the page alone: ~a"
                                       (length (mark-strips mark)) why)))))))

(defun unlike-words-description (ways)
  "How a word unlike the rest is, from its WAYS ((KEY OWN USUAL WORDS)...), in
words: darker ink, a lower baseline."
  (remove-duplicates (mapcar (lambda (w) (format nil (fifth (assoc (first w) *scan-measures*)) (fourth w))) ways)
                     :test #'string=))

(defparameter *scan-looks* '(:ink :edges :noise)
  "The measures of *SCAN-MEASURES* that tell how a word looks; the others
tell where it sits.")

(defparameter *black-and-white-most* 4
  "The most grey levels a scanned picture may hold to be black and white
\(BLACK-AND-WHITE-P): one bit a pixel, as a fax (CCITT) or JBIG2 picture
keeps it, or black and white with a level or two between.")

(defun black-and-white-detail-p (detail)
  "True when a scanned picture holding DETAIL (a SCAN-DETAIL, or NIL) is
black and white: kept one bit a pixel and holding *BLACK-AND-WHITE-MOST*
grey levels or fewer. A picture of more bits that holds as few levels may
have been drawn flat by a program, and is judged as any other."
  (and detail (scan-detail-one-bit detail) (<= (scan-detail-greys detail) *black-and-white-most*)))

(defun looks-kept (odd detail)
  "ODD, words unlike the rest as UNLIKE-WORDS gives them, of a scanned picture
holding DETAIL (a SCAN-DETAIL): on a black and white picture
\(BLACK-AND-WHITE-DETAIL-P) only how they are turned, and the words unlike
in no other way left out. Its ink, edges and paper hold no grey to tell
them by (*SCAN-LOOKS*), and where a word sits is read too roughly there:
honest pages kept as fax at 200 dots an inch gave words a pixel or two off
their lines in 7 of 13 documents."
  (if (black-and-white-detail-p detail)
      (loop for (word . ways) in odd
            for kept = (remove-if (lambda (way) (or (member (first way) *scan-looks*) (eq (first way) :offset)))
                                  ways)
            when kept collect (cons word kept))
      odd))

(defun looks-and-sits-unlike-p (ways &optional paper)
  "True when the WAYS ((KEY OWN USUAL WORDS)...) a word is unlike the rest
hold both a way it looks and a way it sits. The way it looks is edges
sharper than its line's, or paper straying half as far as the page's blank
PAPER or less (BLANK-PAPER-NOISE). Then two measures apart from each other
agree, and the finding says so, still worth a look at most. Its ink alone
is not enough: a stamp, a form filled in or a line printed in another pass
has another ink and sits apart for one cause; and narrow strokes read as
softer edges and, within a word's box, as cleaner paper. Nor is a look
told beside a word's row alone (ROWS-UNLIKE), which is a rougher measure
than a line's."
  (and (some (lambda (w) (destructuring-bind (key own usual words &optional block beside glyph) w
                           (declare (ignore words beside glyph))
                           (and (not (eq block :row))
                                (case key
                                  (:edges (< own usual))
                                  (:noise (and paper (< own usual) (<= own (/ paper 2))))))))
             ways)
       (some (lambda (w) (not (member (first w) *scan-looks*))) ways)))
