;;;; scans.lisp --- A document's scanned pictures, each read once.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each scanned picture of a page is read once into a SCAN-PICTURE: its pixels,
;;;; words, characters and marks, and what the checks of scans measured on it. A
;;;; page kept as strips is joined, and a picture kept twice is read once.

(in-package #:palimpsest)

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
                           (plain (remove-if (lambda (g) (word-box-faint (glyph-word g))) glyphs))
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
they would take them past *SCAN-CHARACTERS-IN-ALL*. The characters let go
stay counted, so every picture after the first let go is let go too, and the
characters read are those of the pages before it. As a second value, true
when they were let go."
  (let ((now (+ counted (length (scan-picture-glyphs scan)))))
    (if (> now *scan-characters-in-all*)
        (progn (setf (scan-picture-glyphs scan) '()) (values now t))
        (values now nil))))

(defun marks-kept (scan counted)
  "How many pixels the marks of the scanned pictures read so far keep, COUNTED
before SCAN, once SCAN's are counted too: SCAN's marks let go when they would
take them past *MARKS-PIXELS-IN-ALL*, its marks then :LET-GO. The marks let
go are not counted, so a later picture whose marks still fit keeps them."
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
