;;;; word-findings.lisp --- What is said of scanned words unlike the rest.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The words and characters unlike.lisp and off-line.lisp set apart are told in
;;;; findings: each with the ways it is unlike the words beside it, several of one
;;;; place as an area.

(in-package #:palimpsest)

(defun scan-areas (odd bands)
  "The blocks of lines of a scanned picture set apart together and its bands
of paper set apart, from ODD, its words unlike the rest (UNLIKE-WORDS), and
BANDS (PAPER-BANDS), those over the same rows and columns made one, as two
values. The first is the areas, each (X0 Y0 X1 Y1 BANDS MEMBERS). It holds
its box in the picture made level, its bands, and its words each with one
way it is unlike the rest, (WORD . WAY), from the top of the page down; and
the words of ODD with their ways not of a block, each (WORD WAY...), told on
their own wherever they stand, so that a word pasted into a band printed
again keeps its place in the report."
  (let ((areas '()) (blocks '()))
    (loop for (word . ways) in odd
          do (dolist (way ways)
               (when (consp (fifth way))
                 (let ((entry (or (assoc (fifth way) blocks) (car (push (list (fifth way)) blocks)))))
                   (push (cons word way) (cdr entry))))))
    (loop for (nil . members) in (nreverse blocks)
          for words = (mapcar #'car members)
          do (push (list (reduce #'min words :key #'word-box-x0) (reduce #'min words :key #'word-box-y0)
                         (reduce #'max words :key #'word-box-x1) (reduce #'max words :key #'word-box-y1)
                         '() (reverse members))
                   areas))
    (dolist (band bands)
      (push (list (paper-band-x0 band) (paper-band-top band) (paper-band-x1 band) (paper-band-bottom band)
                  (list band) '())
            areas))
    ;; those over the same rows and columns made one, until no two are
    (setf areas (nreverse areas))
    (loop for merged = nil
          do (loop for (a . rest) on areas until merged
                   do (dolist (b rest)
                        (destructuring-bind (ax0 ay0 ax1 ay1 abands amembers) a
                          (destructuring-bind (bx0 by0 bx1 by1 bbands bmembers) b
                            (when (and (< ay0 by1) (< by0 ay1) (< ax0 bx1) (< bx0 ax1))
                              (setf areas (cons (list (min ax0 bx0) (min ay0 by0) (max ax1 bx1) (max ay1 by1)
                                                      (append abands bbands) (append amembers bmembers))
                                                (remove b (remove a areas)))
                                    merged t)
                              (return))))))
          while merged)
    ;; the words' other ways, each word of its own
    (values (sort areas #'< :key #'second)
            (loop for (word . ways) in odd
                  for others = (remove-if (lambda (way) (consp (fifth way))) ways)
                  when others collect (cons word others)))))

(defun odd-way-words (key own usual &optional glyph mark)
  "One way a word of a scanned picture is unlike the words beside it,
in words: KEY of *SCAN-MEASURES* with its OWN value and the USUAL one. For
:CHARACTER, GLYPH is the character and MARK draws the picture it is in."
  (case key
    (:character (format nil "its character at ~a ~,1f pixels ~:[above~;below~] the line through its neighbours' feet"
                        (pixels-words mark (glyph-x0 glyph) (glyph-y0 glyph) (glyph-x1 glyph) (glyph-y1 glyph))
                        (abs own) (plusp own)))
    (:ink (format nil "ink grey ~d, the words beside it ~d" (round own) (round usual)))
    (:edges (format nil "half-tones ~,2f of its ink, the words beside it ~,2f" own usual))
    (:noise (format nil "paper straying ~,1f, the words beside it ~,1f" own usual))
    (:offset (format nil "its baseline ~,1f pixels ~:[above~;below~] its line's" (abs own) (plusp own)))
    (:turn (format nil "turned ~,1f° ~:[anticlockwise~;clockwise~] against its line" (abs own) (plusp own)))))

(defun scan-row (scan x y)
  "The row of SCAN's picture as it was, before it was made level, of the
pixel at X in its row Y made level."
  (round (+ y (* (or (scan-picture-tilt scan) 0) x))))

(defun words-beside-words (scan words)
  "A clause saying that WORDS, words of a line of SCAN beside the word named
in it (OTHERS-APART), differ from the words over and under them where the
word named does not, with the box round them in the picture and the honest
causes of such a line."
  (let ((m (scan-picture-mark scan))
        (x0 (reduce #'min words :key #'word-box-x0)) (y0 (reduce #'min words :key #'word-box-y0))
        (x1 (reduce #'max words :key #'word-box-x1)) (y1 (reduce #'max words :key #'word-box-y1)))
    (format nil "the words over and under it are as it is, and the ~:[word~;words~] beside it (~a) ~
                 ~:[differs~;differ~] from those over and under ~:[it~;them~] the other way: the line's ~
                 difference lies with them. Values printed in another pass than their labels, or a column ~
                 running into other text, give such a line"
            (rest words) (pixels-words m x0 (scan-row scan x0 y0) x1 (scan-row scan x0 y1))
            (rest words) (rest words))))

(defun odd-word-details (scan odd)
  "For each word of ODD, (WORD WAY...) of SCAN, where it is on the page and
in the picture and each way it is unlike the words beside it, in words; and
for a way that keeps the words beside it that stand apart in its stead, where
those are (WORDS-BESIDE-WORDS)."
  (let ((m (scan-picture-mark scan)))
    (loop for (word . ways) in odd
          collect (destructuring-bind (x0 y0 x1 y1)
                      (picture-page-box m word (scan-picture-width scan) (scan-picture-height scan)
                                        (scan-picture-tilt scan))
                    (declare (ignore x1 y1))
                    (format nil "at x ~d, y ~d (~a): ~{~a~^; ~}"
                            (round x0) (round y0)
                            (pixels-words m (word-box-x0 word) (scan-row scan (word-box-x0 word) (word-box-y0 word))
                                          (word-box-x1 word) (scan-row scan (word-box-x0 word) (word-box-y1 word)))
                            (append (loop for (key own usual nil nil beside glyph) in ways
                                          collect (odd-way-words key own usual glyph m)
                                          when beside collect (words-beside-words scan beside))
                                    (when (some (lambda (way) (eq (fifth way) :pair)) ways)
                                      (list (format nil "set beside the words it stands with, which stand as far apart ~
                                                         the other way: one of them was moved or put there")))
                                    (when (some (lambda (way) (eq (fifth way) :row)) ways)
                                      (list (format nil "alone on its line, so set beside the words of its row, where ~
                                                         a word written by hand or a form's printed word among ~
                                                         typed ones stands apart too")))))))))

(defparameter *odd-words-rules*
  '("A page scanned in one go has one ink, one blur and one paper throughout, and its words stand on their lines; a ~
     word whose edges are sharper than its line's, or whose paper strays half as far as the page's blank paper or ~
     less, and that also sits off its line or turned was put there another way: two measures apart from each other ~
     agree. Honest scans have such words too (a line printed in another pass, a heading, a word the light or the ~
     paper's curl set apart), so it is worth a look, not proof: a strong sign comes only from pixels the same where ~
     no scanner makes them so, or from the file's own structure. Another ink and another place alone come together ~
     from one cause, as a stamp, a form filled in or a line printed in another pass have them; and a word of narrow ~
     strokes reads as softer at its edges and cleaner within its box."
    "A page scanned or photographed in one go has one ink, one blur and one paper, changing little from one word to ~
     the next however the light and focus change across it, and its words stand on their lines, however the paper ~
     curls; words whose ink is darker or lighter, whose edges are sharper or softer, or whose paper is cleaner or ~
     noisier than the words on both sides of them, or that step off their line from both sides, were put there ~
     another way: pasted or printed over the scan, or a stamp, a form filled in or a line printed in another pass."
    "A page scanned in one go keeps its words on their lines, however the paper curls; a word whose baseline steps ~
     off its line from both sides, and that is unlike its neighbours in no other way, was moved in the scan, or set ~
     so by the print: a heading, a superscript, a figure in another size or the paper's curl at a fold. On honest ~
     scans such words came on most full pages, a word pasted at the place of a forgery as far off as they, so ~
     the baseline alone is for the record, its place given; a word unlike in another way too is worth a look.")
  "The rules of the findings of words unlike the rest of a scan: of those
unlike it both in how they look and where they sit, of the others, and of
those off their line by the baseline alone (BASELINE-ONLY-P); format
controls of nothing.")

(defun baseline-only-p (ways)
  "True when the WAYS ((KEY OWN USUAL WORDS)...) a word is unlike the rest
are its baseline alone (:OFFSET of *SCAN-MEASURES*), further off than
*BASELINE-ALONE-MOST*: such a word is noted for the record, not named worth
a look (ODD-WORDS-FINDING)."
  (and (every (lambda (way) (eq (first way) :offset)) ways)
       (some (lambda (way) (> (abs (second way)) *baseline-alone-most*)) ways)))

(defparameter *way-kinds*
  '((:ink . :words-ink) (:edges . :words-edges) (:noise . :words-paper) (:offset . :words-baseline)
    (:character . :words-character) (:turn . :words-turn))
  "The kind of *HONEST-KINDS* of a word unlike the rest in each way of
*SCAN-MEASURES*.")

(defun odd-kinds (odd both)
  "The kinds of *HONEST-KINDS* the words ODD, (WORD WAY...), show: with BOTH,
of words unlike their line both in how they look and where they sit."
  (if both
      (list :words-both)
      (remove-duplicates (loop for (nil . ways) in odd
                               append (loop for way in ways collect (cdr (assoc (first way) *way-kinds*)))))))

(defun odd-words-finding (pdf revision scan odd kind &optional place)
  "The finding of the words ODD, (WORD WAY...), of SCAN unlike the rest of it:
for KIND :BOTH, those unlike it both in how they look and where they sit,
and :OTHER, the others, worth a look, PLACE :FIELD when one lies on a place
worth changing; for :BASELINE, those off their line by the baseline alone
\(BASELINE-ONLY-P), and :PROSE, those in running text or boilerplate
\(PLACE-WORTH-CHANGING), for the record. NIL when ODD is empty."
  (when odd
    (let ((page (scan-picture-page scan)) (m (scan-picture-mark scan)) (both (eq kind :both)))
      (found (if (member kind '(:baseline :prose)) :record :look)
             (format nil "On page ~d, ~a has ~:d word~:p unlike the rest of it~a, ~{~a~^, ~}: ~a."
                     (1+ (page-index page)) (scan-named m) (length odd)
                     (cond ((not both) "")
                           ((= (length odd) 1) " both in how it looks and where it sits")
                           (t " both in how they look and where they sit"))
                     (remove-duplicates (loop for (nil . ways) in odd append (unlike-words-description ways))
                                        :test #'string=)
                     (case kind
                       (:baseline
                        (format nil "off ~:[its~;their~] line by the baseline alone, as a heading, a superscript ~
                                     or the paper's curl sets words, or moved in the scan: for the record"
                                (rest odd)))
                       (:prose
                        (format nil "in running text or boilerplate, where a change would serve no one, and ~
                                     honest pages show such words too: for the record"))
                       (t
                        (format nil "pasted into the scan, or printed over it~:[, or a stamp, a form filled in, ~
                                     or printed in another pass~;~]~:[; its grain too faint to tell prints apart, ~
                                     or drawn by a program, as a screenshot or a chart is: worth a look at most~;~]"
                                both (or (not both) (scan-picture-judged scan))))))
             :rule (format nil (ecase kind
                                 (:both (first *odd-words-rules*))
                                 ((:other :prose) (second *odd-words-rules*))
                                 (:baseline (third *odd-words-rules*))))
             :revision (revision-index revision)
             :page (1+ (page-index page))
             :objects (odd-objects scan odd)
             :details (odd-word-details scan odd)
             :evidence (pictures-evidence pdf revision (odd-objects scan odd))
             :kind (odd-kinds odd both)
             :place (if (eq kind :prose) :prose place)
             ;; a word unlike its line in how it looks was put there; one only off its line was moved
             :method (if (some (lambda (o) (some (lambda (w) (member (first w) *scan-looks*)) (cdr o))) odd)
                         :pasted-on-scan
                         :moved-in-scan)))))

(defun scan-word-places (pdf revision scan odd)
  "For each word of ODD, (WORD WAY...), of SCAN, what its place is to a
forger (PLACE-WORTH-CHANGING), read from the line of the page's text it
lies on, a text recognition layer's or the page's own; NIL each where the
page has no text there."
  (let* ((page (scan-picture-page scan)) (m (scan-picture-mark scan))
         (lines (and odd (page-text-lines pdf revision page))))
    (loop for (word) in odd
          collect (and lines
                       (place-worth-changing
                        (line-at-box lines (picture-page-box m word (scan-picture-width scan)
                                                             (scan-picture-height scan) (scan-picture-tilt scan))))))))

(defun area-way-words (key members)
  "How the words of a block of lines, MEMBERS ((WORD . WAY)...), are unlike
the lines about it in the way KEY, in words: the middle of their own values
and of the usual ones."
  (let* ((ways (loop for (nil . way) in members when (eq (first way) key) collect way))
         (own (median-of (mapcar #'second ways)))
         (usual (median-of (mapcar #'third ways))))
    (case key
      (:ink (format nil "ink grey ~d, the lines about it ~d" (round own) (round usual)))
      (:edges (format nil "half-tones ~,2f of its ink, the lines about it ~,2f" own usual))
      (:noise (format nil "paper straying ~,1f, the lines about it ~,1f" own usual))
      (:offset (format nil "baselines ~,1f pixels off their lines" (abs own)))
      (t (format nil "turned ~,1f° against their lines" (abs own))))))

(defun area-finding (pdf revision scan area)
  "The finding of AREA, (X0 Y0 X1 Y1 BANDS MEMBERS) as SCAN-AREAS gives it, a
block of lines of SCAN set apart together from the lines above and below,
for the record."
  (destructuring-bind (x0 y0 x1 y1 bands members) area
    (let* ((page (scan-picture-page scan)) (m (scan-picture-mark scan))
           (words (remove-duplicates (mapcar #'car members)))
           (tall (and words (median-of (mapcar (lambda (w) (- (word-box-y1 w) (word-box-y0 w))) words))))
           (tops (sort (mapcar #'word-box-y0 words) #'<))
           (lines (if words (1+ (loop for (a b) on tops while b count (> (- b a) (/ tall 2)))) 0))
           (keys (remove-duplicates (mapcar (lambda (pair) (first (cdr pair))) members)))
           (band (first bands))
           (paper (and band (if (< (paper-band-paper band) (paper-band-above band)) "darker paper" "lighter paper")))
           (box (picture-page-box m (list x0 y0 x1 y1) (scan-picture-width scan) (scan-picture-height scan)
                                  (scan-picture-tilt scan)))
           (count (reduce #'max bands :key #'paper-band-words :initial-value (length words)))
           (spans (reduce #'max bands :key #'paper-band-lines :initial-value lines)))
      (found :record (format nil "On page ~d, ~a has a block ~:[of ~:d word~:p over ~:d ~
                                  line~:p~;over ~*~:d line~:p, its words not read,~] unlike the rest of it, set apart ~
                                  together from the lines above and below, ~{~a~^, ~}: a shaded row or box, a band ~
                                  printed in another pass, or printed again or retouched there; for the record."
                           (1+ (page-index page)) (scan-named m) (zerop count) count spans
                           (append (and paper (list paper))
                                   (remove-duplicates (unlike-words-description (mapcar #'cdr members))
                                                      :test #'string=)))
             :rule (format nil "A page scanned in one go has one ink, one blur and one paper throughout, however ~
                                evenly or unevenly the light falls across it; a block of lines whose paper stands ~
                                apart from the paper above and below it with edges of its own, or whose ink, edges or ~
                                paper stand apart together from the lines above and below it, by less than a word ~
                                alone must and more than half that, was printed again, retouched or pasted there, or ~
                                printed in another pass. The light's smooth fall across the page is taken out first, ~
                                and a shadow or a curl of the paper fades where a band printed again has edges; a ~
                                block set apart by its ink alone is named only where its paper, its edges or the ~
                                grain of its paper stand apart too, as a band printed again or a patch brings them: a ~
                                line printed darker in a second pass of the press, or set in bold, keeps the page's ~
                                paper, and so cannot be told from one printed so honestly. Honest pages have such ~
                                blocks too, a shaded row or box of a form among them, on 90 of 1,331 honest files ~
                                measured, and none lay at the place of a forgery, so it is for the record, its place ~
                                given.")
             :revision (revision-index revision) :page (1+ (page-index page))
             :objects (objects-at m (list (cons (scan-row scan x0 y0) (scan-row scan x0 y1))))
             :details (list (format nil "from x ~d, y ~d to x ~d, y ~d (~a): ~{~a~^; ~}"
                                    (round (first box)) (round (second box)) (round (third box)) (round (fourth box))
                                    (pixels-words m x0 (scan-row scan x0 y0) x1 (scan-row scan x0 y1))
                                    (append (and band (list (format nil "paper grey ~d, the paper above it ~d and ~
                                                                         below it ~d"
                                                                    (round (paper-band-paper band))
                                                                    (round (paper-band-above band))
                                                                    (round (paper-band-below band)))))
                                            (loop for key in keys collect (area-way-words key members)))))
             :evidence (pictures-evidence pdf revision
                                          (objects-at m (list (cons (scan-row scan x0 y0) (scan-row scan x0 y1)))))
             :method :pasted-on-scan))))

(defun scan-words-sorted (pdf revision scan)
  "SCAN's words unlike the rest of it as their findings sort them: its blocks
of lines and bands of paper set apart together (SCAN-AREAS), then of its
other words, (WORD WAY...) each, those unlike it both in how they look and
where they sit, the rest worth a look, those in running text or boilerplate
\(SCAN-WORD-PLACES) and those off their line by the baseline alone, as six
values: AREAS BOTH OTHER PROSE BASELINE and FIELD, those of the words that
lie on a place worth changing."
  (multiple-value-bind (areas odd) (scan-areas (scan-picture-odd scan) (scan-picture-bands scan))
    (let* ((places (scan-word-places pdf revision scan odd))
           (prose (loop for o in odd for place in places when (eq place :prose) collect o))
           (field (loop for o in odd for place in places when (eq place :field) collect o)))
      (flet ((both-p (o) (looks-and-sits-unlike-p (cdr o) (scan-picture-paper scan)))
             (baseline-p (o) (baseline-only-p (cdr o)))
             (prose-p (o) (member o prose :test #'eq)))
        (values areas
                (remove-if-not (lambda (o) (and (both-p o) (not (prose-p o)))) odd)
                (remove-if (lambda (o) (or (both-p o) (baseline-p o) (prose-p o))) odd)
                (remove-if-not (lambda (o) (and (prose-p o) (not (baseline-p o)))) odd)
                (remove-if-not #'baseline-p odd)
                field)))))

(defun scan-look-words (pdf revision scan)
  "The words of SCAN unlike the rest of it whose finding is worth a look
\(SCAN-WORDS-SORTED), when any of SCAN's words keeps words beside it that
stand apart in its stead (OTHERS-APART); else NIL."
  (when (loop for (nil . ways) in (scan-picture-odd scan) thereis (some #'sixth ways))
    (destructuring-bind (areas both other &rest rest) (multiple-value-list (scan-words-sorted pdf revision scan))
      (declare (ignore areas rest))
      (mapcar #'car (append both other)))))

(defun scan-word-findings (pdf revision scan)
  "The findings of SCAN's words unlike the rest of it (SCAN-WORDS-SORTED):
its blocks of lines and bands of paper set apart together, each one finding
for the record, then its other words unlike the rest, those unlike it both
in how they look and where they sit apart from the others, worth a look at
most; those of them in running text or boilerplate, and those off their
line by the baseline alone, for the record."
  (multiple-value-bind (areas both other prose baseline field) (scan-words-sorted pdf revision scan)
    (flet ((place (words) (and (some (lambda (o) (member o field :test #'eq)) words) :field)))
      (remove nil (append (loop for area in areas collect (area-finding pdf revision scan area))
                          (list (odd-words-finding pdf revision scan both :both (place both))
                                (odd-words-finding pdf revision scan other :other (place other))
                                (odd-words-finding pdf revision scan prose :prose)
                                (odd-words-finding pdf revision scan baseline :baseline)))))))
