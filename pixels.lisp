;;;; pixels.lisp --- The pixels of a scanned page: its grey levels, lines and words.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A page scanned in one go has one ink, one blur and one paper throughout.
;;;; Its picture is read as grey levels, made black and white at the level
;;;; that best parts ink from paper, cut into lines and the lines into words;
;;;; each word's ink, edges and paper are measured.

(in-package #:palimpsest)

(define-package-setting *palimpsest-scan-pixels* (* 60 1000 1000)
  "The most pixels a picture may have for its words to be measured.
A page scanned at 600 dots an inch is some 35 million. Reading a picture
takes about a dozen octets of memory for each of its pixels while it is read,
some 700 MB at the most allowed by default.
- a whole number, 1 or more: the pixels, 60 million by default."
  :values (integer 1 *))

(defun too-many-pixels-words (pixels)
  "Why a picture of PIXELS pixels, more than *PALIMPSEST-SCAN-PIXELS*, is not read, in words."
  (format nil "it has ~:d pixels, more than *palimpsest-scan-pixels* allows" pixels))

(deftype grey-pixels () '(simple-array (unsigned-byte 8) (*)))

;;; Grey levels

(defun colour-space-of (pdf revision value &key (palette t) holders)
  "The colour space VALUE names, as three values: :grey, :rgb, :cmyk or
:indexed; for :indexed (BASE HIGHEST TABLE), BASE the kind of its colours and
TABLE their octets; and, for a space not read here (NIL), why not in words.
With PALETTE false, as for the colours a palette is made of, a palette is not
read. HOLDERS, the numbers of the objects a palette written as a string may
be in (PALETTE-OCTETS), the picture's own first."
  (let ((space (deref pdf revision value)))
    (cond ((null space) nil)
          ((stringp space)
           (cond ((member space '("/DeviceGray" "/G" "/CalGray") :test #'string=) :grey)
                 ((member space '("/DeviceRGB" "/RGB" "/CalRGB") :test #'string=) :rgb)
                 ((member space '("/DeviceCMYK" "/CMYK") :test #'string=) :cmyk)))
          ((consp space)
           (let* ((items (pdf-array-items space)) (name (first items)))
             (cond ((name-p name "/ICCBased")
                    (let* ((object (and (pdf-ref-p (second items))
                                        (revision-object pdf revision (second (second items)))))
                           (n (and object (pdf-get (pdf-indirect-get object :value) "/N"))))
                      (case n (1 :grey) (3 :rgb) (4 :cmyk))))
                   ((name-p name "/CalGray") :grey)
                   ((name-p name "/CalRGB") :rgb)
                   ((member name '("/Separation" "/DeviceN") :test #'equal)
                    (values nil nil (format nil "its colours are the named inks of a ~a space" (subseq name 1))))
                   ((and palette (member name '("/Indexed" "/I") :test #'equal))
                    (palette-of pdf revision items holders))))))))

(defun palette-of (pdf revision items &optional holders)
  "The palette the ITEMS of an /Indexed colour space make, as COLOUR-SPACE-OF
gives it: :indexed and (BASE HIGHEST TABLE); or NIL, NIL and why not, in
words. Its base is never a palette itself, and its table must hold an octet
for each part of each of its colours (PALETTE-OCTETS, with HOLDERS)."
  (let* ((base (colour-space-of pdf revision (second items) :palette nil))
         (highest (deref pdf revision (third items)))
         (parts (case base (:grey 1) (:rgb 3) (:cmyk 4)))
         (table (and parts (typep highest '(integer 0 255))
                     (palette-octets pdf revision (fourth items) (* parts (1+ highest)) holders))))
    (if table
        (values :indexed (list base highest table))
        (values nil nil "its palette cannot be read"))))

(defun grey-of (kind a b c d)
  "The grey level, 0 black to 255 white, of a colour of KIND (:grey, :rgb or
:cmyk) whose parts, each 0 to 255, are A to D."
  (declare (type (integer 0 255) a b c d))
  (ecase kind
    (:grey a)
    (:rgb (round (+ (* 299 a) (* 587 b) (* 114 c)) 1000))
    (:cmyk (let ((k (- 255 d)))
             (round (* (+ (* 299 (- 255 a)) (* 587 (- 255 b)) (* 114 (- 255 c))) k) (* 1000 255))))))

(defun rgb-of (kind a b c d)
  "The red, green and blue, each 0 to 255, of a colour of KIND (:grey, :rgb
or :cmyk) whose parts, each 0 to 255, are A to D, as three values."
  (declare (type (integer 0 255) a b c d))
  (ecase kind
    (:grey (values a a a))
    (:rgb (values a b c))
    (:cmyk (let ((k (- 255 d)))
             (values (round (* (- 255 a) k) 255) (round (* (- 255 b) k) 255) (round (* (- 255 c) k) 255))))))

(defun raw-length (width height bits kind)
  "How many octets the samples of a picture WIDTH by HEIGHT take, BITS to a
sample, its colours of KIND (as RAW-GREY reads them), each row starting on
an octet."
  (* height (ceiling (* width (ecase kind ((:grey :indexed) 1) (:rgb 3) (:cmyk 4)) bits) 8)))

(defun raw-grey (data width height bits kind table invert &optional colours)
  "The grey levels of a picture's samples DATA, WIDTH by HEIGHT, BITS to a
sample, its colours of KIND (:grey, :rgb, :cmyk, or :indexed with TABLE as
COLOUR-SPACE-OF gives it), each row starting on an octet; INVERT for a
Decode array reversing them. NIL when DATA is too short. COLOURS, when
given, an array of three octets a pixel, is filled with each pixel's red,
green and blue."
  (declare (type (simple-array (unsigned-byte 8) (*)) data) (type fixnum width height bits))
  (when (< (length data) (raw-length width height bits kind))
    (return-from raw-grey nil))
  (let* ((parts (ecase kind (:grey 1) (:rgb 3) (:cmyk 4) (:indexed 1)))
         (row (ceiling (* width parts bits) 8))
         (grey (make-array (* width height) :element-type '(unsigned-byte 8)))
         (most (1- (ash 1 bits))))
    (declare (type fixnum parts row most))
    (flet ((sample (y index)
             (declare (type fixnum y index))
             ;; the INDEX-th sample of row Y, as a level 0 to 255 (an index as it is)
             (let ((value (case bits
                            (8 (aref data (+ (* y row) index)))
                            (16 (aref data (+ (* y row) (* index 2))))
                            (t (let ((bit (* index bits)))
                                 (ldb (byte bits (- 8 bits (mod bit 8))) (aref data (+ (* y row) (ash bit -3)))))))))
               (declare (type fixnum value))
               (cond ((eq kind :indexed) value)
                     ((= bits 16) (if invert (- 255 value) value))
                     (t (let ((level (if (= bits 8) value (round (* value 255) most))))
                          (if invert (- 255 level) level)))))))
      (flet ((put (at kind a b c d)
               (setf (aref grey at) (grey-of kind a b c d))
               (when colours
                 (multiple-value-bind (r g bl) (rgb-of kind a b c d)
                   (setf (aref colours (* 3 at)) r (aref colours (+ (* 3 at) 1)) g (aref colours (+ (* 3 at) 2)) bl)))))
        (dotimes (y height grey)
          (dotimes (x width)
            (let ((at (+ (* y width) x)))
              (if (eq kind :indexed)
                  (destructuring-bind (base highest lookup) table
                    (let* ((n (ecase base (:grey 1) (:rgb 3) (:cmyk 4)))
                           (from (* n (min (sample y x) highest))))
                      (if (<= (+ from n) (length lookup))
                          (put at base (aref lookup from) (if (> n 1) (aref lookup (+ from 1)) 0)
                               (if (> n 2) (aref lookup (+ from 2)) 0) (if (> n 3) (aref lookup (+ from 3)) 0))
                          (put at :grey 255 0 0 0))))
                  (let ((k (* x parts)))
                    (put at kind (sample y k) (if (> parts 1) (sample y (+ k 1)) 0)
                         (if (> parts 2) (sample y (+ k 2)) 0) (if (> parts 3) (sample y (+ k 3)) 0)))))))))))

(defun image-grey (image)
  "The grey levels of IMAGE, a picture Tuatara decoded (DECODE-PICTURE)."
  (let* ((width (image-width image)) (height (image-height image)) (channels (image-channels image))
         (pixels (image-pixels image))
         (grey (make-array (* width height) :element-type '(unsigned-byte 8))))
    (declare (type (simple-array (unsigned-byte 8) (*)) pixels grey) (type fixnum width height channels))
    (dotimes (i (* width height) grey)
      (let ((at (* i channels)))
        (setf (aref grey i) (grey-of :rgb (aref pixels at) (aref pixels (+ at 1)) (aref pixels (+ at 2)) 0))))))

(defparameter *picture-filter-names*
  '(("/JBIG2Decode" . "JBIG2") ("/CCITTFaxDecode" . "fax (CCITT)") ("/CCF" . "fax (CCITT)"))
  "The kinds of picture data of one bit a pixel that Poppler's pdftoppm reads
for the package, in the sandbox (BILEVEL-SAMPLES), by the name of their
filter, each with what it is called.")

(defvar *sandbox-cancel* (list nil)
  "What stops a program the examining runs in the sandbox (BILEVEL-SAMPLES):
a cons whose car turns true when the job examining the file is stopped.")

(defparameter *bilevel-parameters*
  '("/K" "/EndOfLine" "/EncodedByteAlign" "/Columns" "/Rows" "/EndOfBlock" "/BlackIs1" "/DamagedRowsBeforeError")
  "The parameters of a fax (CCITT) picture's filter given on to the program
that reads it, each a whole number, true or false; any other is left out.")

(defconstant +picture-image-object+ 4
  "The number of the picture's object in a PDF of one page that draws one
picture (ONE-PAGE-PDF), as the page standing for a picture file is.")

(defun one-page-pdf (width height image data &optional globals)
  "The octets of a PDF of one page WIDTH by HEIGHT points that draws one
picture over the whole of it: object 4, whose dictionary holds the entries
IMAGE (a string, without /Length) and whose stream is DATA; with GLOBALS,
octets kept as object 6 for IMAGE to name."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (places '()))
    (labels ((put (octets) (loop for c across octets do (vector-push-extend c out)))
             (text (format-string &rest arguments) (put (string-octets (apply #'format nil format-string arguments))))
             (object (number head stream)
               (push (cons number (length out)) places)
               (text "~d 0 obj~%~a~%stream~%" number head) (put stream) (text "~%endstream~%endobj~%")))
      (text "%PDF-1.4~%")
      (push (cons 1 (length out)) places)
      (text "1 0 obj~%<< /Type /Catalog /Pages 2 0 R >>~%endobj~%")
      (push (cons 2 (length out)) places)
      (text "2 0 obj~%<< /Type /Pages /Kids [3 0 R] /Count 1 >>~%endobj~%")
      (push (cons 3 (length out)) places)
      (text "3 0 obj~%<< /Type /Page /Parent 2 0 R /MediaBox [0 0 ~d ~d] /Resources << /XObject << /Im1 ~d 0 R >> ~
             >> /Contents 5 0 R >>~%endobj~%"
            width height +picture-image-object+)
      (object +picture-image-object+ (format nil "<< ~a /Length ~d >>" image (length data)) data)
      (let ((drawing (string-octets (format nil "q ~d 0 0 ~d 0 0 cm /Im1 Do Q" width height))))
        (object 5 (format nil "<< /Length ~d >>" (length drawing)) drawing))
      (when globals
        (object 6 (format nil "<< /Length ~d >>" (length globals)) globals))
      (let ((xref (length out)) (count (if globals 7 6)))
        (text "xref~%0 ~d~%0000000000 65535 f ~%" count)
        (loop for n from 1 below count
              do (text "~10,'0d 00000 n ~%" (cdr (assoc n places))))
        (text "trailer~%<< /Size ~d /Root 1 0 R >>~%startxref~%~d~%%%EOF~%" count xref)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun bilevel-pdf (width height filter parameters data &optional globals)
  "The octets of a PDF of one page WIDTH by HEIGHT points that draws a picture
of as many pixels, one bit each, kept as DATA with the filter FILTER
\(a key of *PICTURE-FILTER-NAMES*). PARAMETERS is the filter's parameters
as written, (NAME . VALUE) of *BILEVEL-PARAMETERS*, and GLOBALS, for a JBIG2
picture, the octets of the symbols it shares with others. The picture is
drawn as a stencil, black where a sample is 0, which Poppler draws pixel for
pixel, where it smooths a picture of greys. Nothing of the examined file is
written in it but DATA, GLOBALS and those parameters (ONE-PAGE-PDF)."
  (one-page-pdf width height
                (format nil "/Type /XObject /Subtype /Image /Width ~d /Height ~d /ImageMask true /BitsPerComponent 1 ~
                             /Decode [0 1] /Filter ~a /DecodeParms << ~{~a ~a ~}~@[/JBIG2Globals ~a~]>>"
                        width height filter
                        (loop for (name . value) in parameters
                              append (list name (cond ((pdf-true-p value) "true")
                                                      ((integerp value) value)
                                                      (t "false"))))
                        (and globals "6 0 R"))
                data globals))

(defun bilevel-samples (pdf revision dict data filter width height)
  "The samples of the picture whose dictionary is DICT, WIDTH by HEIGHT
pixels of one bit, kept as DATA with the filter FILTER (fax or JBIG2, a key
of *PICTURE-FILTER-NAMES*), as two values: its samples, one bit each, each
row starting on an octet, as the filter gives them, before its Decode array
and colours are applied (as RAW-GREY reads them); or NIL and why not, in
words. Poppler's pdftoppm reads them in the sandbox (SANDBOX-RUN)
from a PDF of the picture alone (BILEVEL-PDF), never in the editor itself."
  (let* ((parameters (cdr (assoc filter (pdf-stream-filters dict) :test #'equal)))
         (kept (loop for name in *bilevel-parameters*
                     for value = (deref pdf revision (pdf-get parameters name))
                     when (or (typep value '(integer -1000000 1000000)) (pdf-true-p value) (equal value "false")
                              (eq value :false))
                       collect (cons name value)))
         (name (cdr (assoc filter *picture-filter-names* :test #'equal))))
    (multiple-value-bind (globals named) (jbig2-globals pdf revision parameters)
      (when (and named (null globals))
        (return-from bilevel-samples (values nil (format nil "the symbols its ~a shares cannot be read" name))))
    (multiple-value-bind (output start refused)
        (pdftoppm-pixels (bilevel-pdf width height filter kept data globals)
                         '("-gray" "-r" "72" "-aa" "no" "-aaVector" "no") "P5" :width width :height height
                         :most (* width height))
      (if output
          (let* ((row (ceiling width 8))
                 (samples (make-array (* row height) :element-type '(unsigned-byte 8) :initial-element 0)))
            (declare (type (simple-array (unsigned-byte 8) (*)) samples) (type fixnum row start))
            (dotimes (y height)
              (dotimes (x width)
                (when (>= (aref output (+ start (* y width) x)) 128)
                  (setf (ldb (byte 1 (- 7 (mod x 8))) (aref samples (+ (* y row) (ash x -3)))) 1))))
            (values samples nil))
          (values nil (format nil "its ~a could not be read: ~a" name refused)))))))

(defun slow-page-watch (page pages)
  "A function for SANDBOX-RUN's :WATCH while page PAGE of PAGES is drawn: past
*PALIMPSEST-SLOW-PAGE-SECONDS* it says each time it is called that the page is
slow (*SHUT-IN-PROGRESS*), a report left out being made good by the next, and
gives :SKIPPED once SKIP-FILE is there."
  (let ((slow (+ (get-internal-real-time) (* *palimpsest-slow-page-seconds* internal-time-units-per-second)))
        (skip (and *skips-directory* (skip-file *skips-directory* page))))
    (lambda ()
      (when (> (get-internal-real-time) slow)
        (cond ((and skip (path-kind skip :follow nil)) :skipped)
              (t (funcall *shut-in-progress* (list "slow page" page pages))
                 nil))))))

(defparameter *page-drawn-resolution* 288
  "The resolution, in pixels an inch, a page is drawn at (DRAWN-PAGE): four
pixels a point, so that a line half a point wide is drawn solid.")

(defparameter *page-drawn-finely* 576
  "The resolution, in pixels an inch, the area round a white shape is drawn
at again before the shape is called a strong sign (DRAWING-RING-CAUSE):
eight pixels a point, so that a round dot half a point across is ink of some
width, not one dark pixel.")

(defparameter *page-drawn-pixels-most* 9000000
  "The most pixels one picture of a page holds (DRAWN-PAGE). A page larger
than that at the resolution asked for is drawn in pieces (PAGE-DRAWN); an
area larger still is drawn at a resolution lower, to keep within it.")

(defun pdftoppm-pixels (octets arguments kind &key width height (most (* 1024 1024)) seconds any-errors watch)
  "The pixels Poppler's pdftoppm draws of OCTETS, a PDF shown to it as a file
of its own from a file in memory, run in the sandbox (SANDBOX-RUN) with
ARGUMENTS for at most SECONDS (NIL: as long as the sandbox lets any program
run): a picture of KIND, \"P5\" (grey, an octet a pixel) or \"P6\" (red,
green and blue), WIDTH by HEIGHT pixels when they are given, of at most MOST
pixels. Four values: the octets it printed, where its pixels start in them,
NIL, and the width and height of the picture; or NIL, NIL and in words why
not, for a program that failed, ran out of time, gave no picture or one of
another size, or said it met an error (it draws blank what it cannot
read). With ANY-ERRORS, a picture it gives after errors is taken. WATCH,
when given, is called while it runs, as SANDBOX-RUN calls it: :SKIPPED
from it stops the program, the reason then \"skipped while slow to
draw\"."
  (let ((channels (if (equal kind "P6") 3 1)))
    (multiple-value-bind (output outcome said)
        (call-with-memory-file "palimpsest-picture" octets
                               (lambda (fd)
                                 (apply #'sandbox-run "pdftoppm" (append arguments '("/tmp/picture.pdf"))
                                        :files (list (cons "/tmp/picture.pdf" fd))
                                        :output-limit (+ 64 (* most channels))
                                        :cancel *sandbox-cancel*
                                        (append (and seconds (list :seconds seconds))
                                                (and watch (list :watch watch))))))
      (let* ((lines (and (eq outcome :done) (picture-header-lines output)))
             (start (and lines (fourth lines)))
             (wide (and lines (first lines))) (high (and lines (second lines)))
             (error (find-if (lambda (line) (search "Error" line))
                             (uiop:split-string (or said "") :separator '(#\Newline)))))
        (if (and lines (equal (third lines) kind)
                 (or (null width) (eql wide width)) (or (null height) (eql high height))
                 (= (length output) (+ start (* wide high channels)))
                 (or any-errors (not error)))
            (values output start nil wide high)
            (values nil nil (if (eq outcome :done)
                                (if error
                                    (escape-controls (string-trim " " error))
                                    "pdftoppm gave no picture")
                                (case outcome
                                  (:skipped "skipped while slow to draw")
                                  (:timeout (if seconds
                                                (format nil "pdftoppm did not draw it within ~a"
                                                        (duration-words seconds))
                                                (sandbox-outcome-words outcome said :label "pdftoppm")))
                                  (t (sandbox-outcome-words outcome said :label "pdftoppm"))))))))))

(defun duration-words (seconds)
  "SECONDS as words: \"two minutes\" for 120, \"45 seconds\" for 45."
  (if (and (>= seconds 60) (zerop (mod seconds 60)))
      (format nil "~r minute~:p" (floor seconds 60))
      (format nil "~d second~:p" seconds)))

(defun picture-header-lines (octets)
  "The header of OCTETS, a picture as pdftoppm prints it (\"P6\", a new line,
the width and height, a new line, \"255\" and a new line), as a list
\(WIDTH HEIGHT KIND START), START where its pixels begin; NIL when it has none."
  (let* ((end (min (length octets) 64))
         (text (map 'string #'code-char (subseq octets 0 end)))
         (lines (uiop:split-string text :separator '(#\Newline))))
    (when (and (>= (length lines) 4) (string= (third lines) "255"))
      (let ((size (uiop:split-string (second lines) :separator " ")))
        (when (= (length size) 2)
          (let ((wide (ignore-errors (parse-integer (first size))))
                (high (ignore-errors (parse-integer (second size)))))
            (when (and wide high (plusp wide) (plusp high))
              (list wide high (first lines)
                    (+ (length (first lines)) (length (second lines)) (length (third lines)) 3)))))))))

(defstruct (drawn-page (:constructor make-drawn-page (page pixels start width height left top across down scale))
                       (:copier nil) (:predicate nil))
  "A PAGE, or an area of it, as pdftoppm drew it (DRAWN-PAGE): its PIXELS,
octets of red, green and blue by rows from the top, beginning at START,
WIDTH by HEIGHT of them, the page turned by its /Rotate as it is shown. The
area's top left pixel is LEFT across and TOP down in the whole page, drawn
ACROSS by DOWN pixels at SCALE pixels a point."
  page pixels start width height left top across down scale)

(defun drawn-cell (drawn x y)
  "The column and row of the pixel of DRAWN, a DRAWN-PAGE, the point X Y of
its page lies in, as a cons; NIL when it lies outside what was drawn."
  (multiple-value-bind (right low) (shown-place (drawn-page-page drawn) x y)
    (let ((column (- (floor (* right (drawn-page-across drawn))) (drawn-page-left drawn)))
          (row (- (floor (* low (drawn-page-down drawn))) (drawn-page-top drawn))))
      (and (< -1 column (drawn-page-width drawn)) (< -1 row (drawn-page-height drawn)) (cons column row)))))

(defun drawn-page (pdf revision page &key (resolution *page-drawn-resolution*) box (seconds *palimpsest-draw-seconds*)
                                     without)
  "PAGE as REVISION of PDF draws it, from the file as that save left it, by
pdftoppm in the sandbox (PDFTOPPM-PIXELS), turned by its /Rotate as it is
shown, at RESOLUTION pixels an inch: the whole page, or with BOX, (X0 Y0 X1
Y1) on the page, only the area it covers, at a resolution lower when that is
more than *PAGE-DRAWN-PIXELS-MOST* pixels. A DRAWN-PAGE, or NIL and in words
why not. A picture pdftoppm gives after errors in the file is taken, drawn as
far as it could; layers a reader hides as the file is viewed are left out, and
so is the text of WITHOUT, a list of the page's text marks (VIEWED-COPY). Takes
one run of pdftoppm, of at most SECONDS; past *PALIMPSEST-SLOW-PAGE-SECONDS* you
are told the page is slow and may skip it (SLOW-PAGE-WATCH,
PALIMPSEST-SKIP-SLOW-PAGE)."
  (destructuring-bind (x0 y0 x1 y1) (page-media page)
    (let* ((turned (oddp (mod (round (or (page-rotate page) 0) 90) 4)))
           (wide (if turned (- y1 y0) (- x1 x0))) (high (if turned (- x1 x0) (- y1 y0)))
           (corners (and box (destructuring-bind (a b c d) box
                               (loop for (x y) in (list (list a b) (list c b) (list a d) (list c d))
                                     collect (multiple-value-list (shown-place page x y))))))
           (part (if corners
                     (list (max 0 (reduce #'min corners :key #'first)) (max 0 (reduce #'min corners :key #'second))
                           (min 1 (reduce #'max corners :key #'first)) (min 1 (reduce #'max corners :key #'second)))
                     (list 0 0 1 1)))
           (points (max 1 (* (- (third part) (first part)) wide (- (fourth part) (second part)) high)))
           (resolution (min resolution (* 72 (sqrt (/ *page-drawn-pixels-most* points)))))
           (scale (/ resolution 72))
           (across (max 1 (round (* wide scale)))) (down (max 1 (round (* high scale))))
           (left (floor (* (first part) across))) (top (floor (* (second part) down)))
           (crop (and box (list "-x" (princ-to-string left) "-y" (princ-to-string top)
                                "-W" (princ-to-string (max 1 (- (ceiling (* (third part) across)) left)))
                                "-H" (princ-to-string (max 1 (- (ceiling (* (fourth part) down)) top)))))))
      (multiple-value-bind (copy why) (viewed-copy pdf revision without)
        (unless copy (return-from drawn-page (values nil why)))
        (multiple-value-bind (output start refused width height)
            (pdftoppm-pixels copy
                             (append (list "-f" (princ-to-string (1+ (page-index page)))
                                           "-l" (princ-to-string (1+ (page-index page)))
                                           "-r" (format nil "~,3f" resolution))
                                     crop)
                             "P6"
                             :most (+ *page-drawn-pixels-most* (* 4 (ceiling (sqrt *page-drawn-pixels-most*))))
                             :seconds seconds :any-errors t
                             :watch (slow-page-watch (1+ (page-index page)) (length (pages-of pdf revision))))
          (cond ((null output) (values nil refused))
                ;; the whole page: its own size as drawn says where each point lies
                ((null box) (make-drawn-page page output start width height 0 0 width height
                                             (/ (max width height) (max 1 wide high))))
                (t (make-drawn-page page output start width height left top across down scale))))))))

(defun viewed-copy (pdf revision &optional without)
  "The octets of REVISION of PDF as a reader shows them on screen: the file
as that save left it, and a save more when something of it is to be left out.
A layer (optional content group) shown as the file opens but hidden by its
/Usage /View /ViewState /OFF in a reader that applies /OCProperties /D /AS on
viewing, as Acrobat does, is listed off as the file opens
\(VIEW-HIDDEN-LAYERS). The text of WITHOUT, a list of text marks, is not
painted (TEXT-UNPAINTED); everything else stays where it was. An encrypted
file is taken as it is. NIL and in words why, when the text cannot be left
out. Takes time in proportion to the file and the streams WITHOUT is in."
  (let* ((octets (pdf-octets pdf))
         (hidden (hidden-layers pdf revision))
         (viewed (view-hidden-layers pdf revision))
         (root (pdf-get (revision-trailer revision) "/Root"))
         (catalogue (and (not (subsetp viewed hidden)) (pdf-ref-p root)
                         (object-text-with
                          pdf revision (pdf-ref-p root)
                          (list (cons "/OCProperties"
                                      (format nil "<< /OCGs ~a /D << /BaseState /ON /OFF [~{~d 0 R~^ ~}] >> >>"
                                              (pdf-value-text
                                               (pdf-get (dref pdf revision (catalogue pdf revision) "/OCProperties")
                                                        "/OCGs"))
                                              (union hidden viewed)))))))
         (streams (and without (text-unpainted pdf revision without))))
    (cond ((or (copy-refusal revision) (not (or catalogue without)))
           (if (revision-latest revision)
               octets
               (subseq octets 0 (min (length octets) (revision-end revision)))))
          ((and without (null streams)) (values nil "the text under the shape could not be left out of the drawing"))
          (t (let ((save (make-copy-save pdf revision)) (info (first-free-number pdf)))
               (when catalogue (save-object save (pdf-ref-p root) catalogue :generation (or (third root) 0)))
               (loop for (number dictionary data generation) in streams
                     do (save-object save number (list dictionary (format nil "~%stream~%") data
                                                       (format nil "~%endstream"))
                                     :generation generation))
               (save-object save info "<< >>")
               (copy-save-ended pdf save revision (1+ info) info)
               (subseq (copy-save-octets save) 0 (copy-save-fill save)))))))

(defun text-unpainted (pdf revision marks)
  "The streams of REVISION that show the text MARKS, written so that it is not
painted, each a list of its object number, its dictionary as text, its octets
and its generation: a text render mode that paints nothing (3 Tr, or 7 Tr for
text clipped to) is set before each operator showing them and the mode it had
after it, so that all else is drawn as it was. NIL when one of the streams
cannot be written so."
  (let ((streams (make-hash-table)))
    (dolist (m marks)
      (destructuring-bind ((from-number . from) to-number . to) (mark-shown m)
        (push (list from 1 (if (< (mark-mode m) 4) 3 7)) (gethash from-number streams))
        (push (list to 0 (mark-mode m)) (gethash to-number streams))))
    (flet ((before-p (a b)
             ;; the mode set back after one operator before that set for the next
             (or (< (first a) (first b)) (and (= (first a) (first b)) (< (second a) (second b))))))
      (loop for number being the hash-keys of streams using (hash-value modes)
            for object = (revision-object pdf revision number)
            for data = (and object (stream-data pdf object))
            for pieces = (let ((at 0) (pieces '()))
                           ;; a form drawn twice shows its text by the same operators
                           (loop for (one next) on (sort modes #'before-p)
                                 unless (or (null data) (equal one next))
                                   do (push (subseq data at (first one)) pieces)
                                      (push (format nil "~%~d Tr~%" (third one)) pieces)
                                      (setf at (first one)))
                           (nreverse (cons (subseq data at) pieces)))
            for text = (and data (object-text-with
                                  pdf revision number
                                  (list (cons "/Length" (princ-to-string (reduce #'+ pieces :key #'length)))
                                        '("/Filter" . "null") '("/DecodeParms" . "null"))))
            unless text do (return nil)
            collect (list number text pieces (or (pdf-indirect-get object :generation) 0))))))

(defun jbig2-globals (pdf revision parameters)
  "The octets of the segments a JBIG2 picture shares with others, kept in the
stream its filter's PARAMETERS name as /JBIG2Globals, as two values: the
octets or NIL, and true when PARAMETERS name such a stream at all."
  (let* ((ref (pdf-get parameters "/JBIG2Globals"))
         (object (and (pdf-ref-p ref) (revision-object pdf revision (second ref)))))
    (values (and object (decoded-data pdf object)) (pdf-ref-p ref))))

(defparameter *jbig2-segments-most* 100000
  "The most segment headers of one JBIG2 stream read (JBIG2-SEGMENTS); a
stream holding more is read that far.")

(defun jbig2-segments (octets)
  "The segment headers of OCTETS, JBIG2 data as a PDF keeps it (segments one
after another, no file header), each (NUMBER TYPE REFERRED): the segment's
number, its type (0 a symbol dictionary, 4, 6 and 7 text regions, 36, 38 and
39 generic regions, 48 the page's information...) and the numbers of the
segments it refers to. Only the headers are read, by the lengths they give,
never the picture they code; reading stops at the end of OCTETS, at a header
cut short or not as the standard (ITU-T T.88) writes it, at a segment of a
length not given, and after *JBIG2-SEGMENTS-MOST* of them."
  (let ((at 0) (end (length octets)) (out '()))
    (flet ((u32 (i) (logior (ash (aref octets i) 24) (ash (aref octets (+ i 1)) 16)
                            (ash (aref octets (+ i 2)) 8) (aref octets (+ i 3)))))
      (loop repeat *jbig2-segments-most*
            while (<= (+ at 6) end)
            do (let* ((number (u32 at)) (flags (aref octets (+ at 4))) (count (ash (aref octets (+ at 5)) -5))
                      (here (+ at 5)) (referred '()))
                 (cond ((<= count 4) (incf here))
                       ((and (= count 7) (<= (+ here 4) end))
                        (setf count (logand (u32 here) #x1FFFFFFF))
                        (incf here (+ 4 (ceiling (1+ count) 8))))
                       (t (return)))
                 (let ((size (cond ((<= number 256) 1) ((<= number 65536) 2) (t 4))))
                   (when (> (+ here (* count size) (if (logbitp 6 flags) 4 1) 4) end) (return))
                   (dotimes (k count)
                     (push (case size
                             (1 (aref octets here))
                             (2 (logior (ash (aref octets here) 8) (aref octets (1+ here))))
                             (t (u32 here)))
                           referred)
                     (incf here size)))
                 (incf here (if (logbitp 6 flags) 4 1))
                 (let ((length (u32 here)))
                   (push (list number (logand flags #x3F) (nreverse referred)) out)
                   (when (= length #xFFFFFFFF) (return))
                   (setf at (+ here 4 length))))))
    (nreverse out)))

(defun jbig2-symbol-coded-p (pdf revision dict data)
  "True when a JBIG2 picture, whose dictionary is DICT and whose data is DATA,
draws its characters from a symbol dictionary: a text region segment of
it (type 4 or 6) refers to a symbol dictionary segment (type 0) of its own
data or of the segments it shares (/JBIG2Globals). The coder then prints
every character of one shape it matched from one stored print. A text
region its coder says is lossless (type 7) is not counted, nor a picture of
generic regions alone."
  (let* ((parameters (cdr (assoc "/JBIG2Decode" (pdf-stream-filters dict) :test #'equal)))
         (globals (jbig2-globals pdf revision parameters))
         (segments (append (and globals (jbig2-segments globals)) (and data (jbig2-segments data))))
         (dictionaries (loop for (number type) in segments when (= type 0) collect number)))
    (and dictionaries
         (some (lambda (segment)
                 (and (member (second segment) '(4 6)) (intersection (third segment) dictionaries)))
               segments)
         t)))

(defun picture-sample-bits (pdf revision dict)
  "The bits each pixel of the picture whose dictionary is DICT takes in its
samples, as its depth and colour space give them: 64, four colours of 16
bits, when they do not say."
  (if (pdf-true-p (dref pdf revision dict "/ImageMask"))
      1
      (let ((bits (dref pdf revision dict "/BitsPerComponent")))
        (* (if (member bits '(1 2 4 8 16)) bits 16)
           (case (colour-space-of pdf revision (pdf-get dict "/ColorSpace"))
             ((:grey :indexed) 1) (:rgb 3) (t 4))))))

(defvar *picture-file* nil
  "The picture file examined as one scanned page while its findings are
made, a PICTURE-FILE; NIL while a PDF's are. The page's checks then read its
pixels, call it the picture and name no object or picture number.")

(defun pictures-evidence (pdf revision objects)
  "The evidence of each picture of OBJECTS, object numbers in REVISION of PDF
\(OBJECT-EVIDENCE), one after another; none while a picture file is
examined (*PICTURE-FILE*), whose picture is the whole file."
  (unless *picture-file*
    (loop for object in objects append (object-evidence pdf revision object))))

(defun picture-one-bit-p (pdf revision number)
  "True when the picture object NUMBER of REVISION is kept one bit a pixel:
an image mask, a fax (CCITT) or JBIG2 picture, or one bit for each sample of
greys or of a palette. NIL for a picture file examined as a page."
  (let* ((object (and (not *picture-file*) (revision-object pdf revision number)))
         (dict (and object (pdf-indirect-get object :value))))
    (and dict
         (or (= 1 (picture-sample-bits pdf revision dict))
             (some (lambda (filter) (assoc (car filter) *picture-filter-names* :test #'equal))
                   (pdf-stream-filters dict)))
         t)))

(defparameter *picture-kinds* '((:png . "PNG") (:jpeg . "JPEG") (:tiff . "TIFF"))
  "The kinds of picture file examined as one scanned page, each with its name.")

(defstruct (picture-file (:copier nil) (:predicate nil))
  "A picture file examined as one scanned page. KIND is its kind, a key of
*PICTURE-KINDS*. WIDTH and HEIGHT are its pixels, GREY their grey levels, a
row after another from the top, and COLOURS, for one in colours, its pixels
as (OCTETS . CHANNELS) as PICTURE-GREY gives them (NIL for one in greys).
REFUSAL is why its pixels were not read, in words, or NIL. SECTIONS is what
it says of itself, the sections of a note (OCTETS-METADATA). TABLES is, for
a JPEG, the octets of its quantisation tables, the quality its first stands
for, that table and whether it is libjpeg's own (JPEG-TABLES). DAMAGE is
the decoder's words when it said the file is damaged and filled in what it
could not read, or NIL. CREDENTIALS is its content credentials,
each manifest a CREDENTIAL (PICTURE-CREDENTIALS). JPEG-TIFF is true for a
TIFF that keeps its pixels as JPEG data (TIFF-JPEG-P), which the measure of
an image generator's pattern does not read (PICTURE-LOSSY-P). LAYOUT is,
for a JPEG, how it is laid out before its picture data, with its EXIF
thumbnail (JPEG-LAYOUT)."
  kind (width 0) (height 0) grey colours refusal (sections '()) tables (credentials '()) jpeg-tiff layout damage)

(defparameter *largest-picture-side* 16384
  "The most pixels across or down a picture is turned into pixels at: the
decoder makes a larger one smaller, so such a picture is refused, as its
pixels would not be its own.")

(defun picture-damage (notes)
  "The decoder's words in NOTES (as DECODE-PICTURE gives them) when it said
the picture is damaged, what it drew only part of it; NIL else."
  (let ((note (find-if (lambda (n) (search "damaged" (car n))) notes)))
    (and note (string-trim ", " (car note)))))

(defun picture-size-refusal (width height &optional decoded-width decoded-height)
  "Why a picture of WIDTH by HEIGHT pixels, decoded to DECODED-WIDTH by
DECODED-HEIGHT when given, is not read, in words; NIL when it is read: a
side over *LARGEST-PICTURE-SIDE*, or pixels decoded to another size than it
gives, as a decoder sizing it to fit leaves them."
  (cond ((> (max width height) *largest-picture-side*)
         (format nil "it is ~:d by ~:d pixels, more than ~:d across or down can be read as they are"
                 width height *largest-picture-side*))
        ((and decoded-width (or (/= decoded-width width) (/= decoded-height height)))
         (format nil "it decodes to ~:d by ~:d pixels, not the ~:d by ~:d it gives"
                 decoded-width decoded-height width height))))

(defun decode-refusal (notes otherwise)
  "Why a picture could not be turned into pixels, in words: the first of
NOTES, as DECODE-PICTURE gives them, without the comma and spaces before
it; OTHERWISE when there is none."
  (string-trim ", " (or (car (first notes)) otherwise)))

(defun picture-grey (pdf revision number)
  "The grey levels of the picture object NUMBER of REVISION, as four values: the
levels, a row after another from the top, its width and its height, and for a
picture in colours its colours as (OCTETS . CHANNELS), each pixel's red, green
and blue first of its CHANNELS octets (NIL for one in greys); or NIL and why
not, in words. Raw samples are read here; a JPEG or a JPEG 2000 is turned into
pixels by Tuatara, in the sandbox (DECODE-PICTURE), and a fax (CCITT) or JBIG2
picture by Poppler, in the sandbox too (BILEVEL-SAMPLES). For a picture file
examined as a page, those of the picture file, read once (*PICTURE-FILE*)."
  (let ((file *picture-file*))
    (when file
      (when (and (picture-file-grey file) (picture-file-damage file))
        (note pdf "The picture was decoded with damage, what the decoder filled in examined as its pixels: ~a"
              (picture-file-damage file)))
      (return-from picture-grey
        (if (picture-file-grey file)
            (values (picture-file-grey file) (picture-file-width file) (picture-file-height file)
                    (picture-file-colours file))
            (values nil (picture-file-refusal file))))))
  (let* ((object (revision-object pdf revision number))
         (dict (and object (pdf-indirect-get object :value)))
         (width (and dict (dref pdf revision dict "/Width"))) (height (and dict (dref pdf revision dict "/Height"))))
    (unless (and (integerp width) (integerp height) (plusp width) (plusp height))
      (return-from picture-grey (values nil "it gives no size")))
    (when (> (* width height) *palimpsest-scan-pixels*)
      (return-from picture-grey (values nil (too-many-pixels-words (* width height)))))
    (let ((refusal (picture-size-refusal width height)))
      (when refusal (return-from picture-grey (values nil refusal))))
    ;; no more octets than the picture's samples take, by its depth and colours as it gives them (four
    ;; colours of 16 bits when it does not say), and a PNG predictor's octet before each row: a stream
    ;; that inflates further is not read on
    (multiple-value-bind (data why)
        (stream-data pdf object
                     :limit (+ 1024 (* height (1+ (ceiling (* width (picture-sample-bits pdf revision dict)) 8)))))
      (cond ((null data) (values nil (or why "its data cannot be read")))
            ((lossy-filter-p why)
             ;; a JPEG 2000 kept in a PDF is a bare codestream or a JP2 file: either is read as :j2k
             (multiple-value-bind (image notes)
                 (decode-picture data (if (equal why "/JPXDecode") :j2k :jpeg) width height)
               (let ((refusal (and image (picture-size-refusal width height (image-width image) (image-height image))))
                     (damage (picture-damage notes)))
                 (when refusal (return-from picture-grey (values nil refusal)))
                 (when (and image damage)
                   (note pdf "In revision ~d, the picture of object ~d was decoded with damage, what the decoder ~
                              filled in examined as its pixels: ~a" (1+ (revision-index revision)) number damage)))
               (if image
                   (values (image-grey image) (image-width image) (image-height image)
                           (and (>= (image-channels image) 3)
                                (not (eq (colour-space-of pdf revision (pdf-get dict "/ColorSpace")) :grey))
                                (cons (image-pixels image) (image-channels image))))
                   (values nil
                           (decode-refusal notes (format nil "the ~:[JPEG~;JPEG 2000~] could not be decoded"
                                                         (equal why "/JPXDecode")))))))
            ((and why (not (assoc why *picture-filter-names* :test #'equal)))
             (values nil (format nil "its pixels are kept as ~a" why)))
            (t
             (when why
               (multiple-value-bind (samples refused) (bilevel-samples pdf revision dict data why width height)
                 (unless samples
                   (return-from picture-grey (values nil refused)))
                 (setf data samples)))
             (let ((mask (pdf-true-p (dref pdf revision dict "/ImageMask")))
                   (bits (let ((b (dref pdf revision dict "/BitsPerComponent")))
                           (cond (why 1) ((integerp b) b))))
                   (decode (deref pdf revision (pdf-get dict "/Decode"))))
               (multiple-value-bind (kind table refused)
                   (if mask :grey (colour-space-of pdf revision (pdf-get dict "/ColorSpace") :holders (list number)))
                 (if (and kind (member (if mask 1 bits) '(1 2 4 8 16))
                          (>= (length data) (raw-length width height (if mask 1 bits) kind)))
                     (let* ((colours (and (not mask)
                                          (not (eq kind :grey))
                                          (not (and (eq kind :indexed) (eq (first table) :grey)))
                                          (make-array (* 3 width height) :element-type '(unsigned-byte 8))))
                            (grey (raw-grey data width height (if mask 1 bits) kind table
                                            ;; a stencil paints its ink where its samples are 0, as a grey picture
                                            ;; is black there, unless its Decode says 1
                                            (eql (and (consp decode) (first (pdf-array-items decode))) 1)
                                            colours)))
                       (if grey
                           (values grey width height (and colours (cons colours 3)))
                           (values nil "its data is shorter than its size")))
                     (values nil (cond (refused)
                                       ((not kind) "its colours are none of grey, RGB, CMYK or a palette of them")
                                       ((not (or mask bits)) "it gives no depth")
                                       ((not (member (if mask 1 bits) '(1 2 4 8 16)))
                                        "its depth is none of 1, 2, 4, 8 or 16 bits")
                                       (t "its data is shorter than its size")))))))))))

;;; Black and white, lines and words

(defun grey-histogram (grey &key (start 0) (end (length grey)) width skipped into)
  "How many of GREY's pixels from START below END are of each grey level, a
vector of 256 whose Kth counts grey K. With SKIPPED, a bit for each row of
GREY, WIDTH wide, the rows whose bit is 1 are left out. The pixels are
counted into INTO when it is given, added to what it holds, else into a new
vector."
  (declare (type grey-pixels grey) (type fixnum start end))
  (let ((counts (or into (make-array 256 :element-type 'fixnum :initial-element 0))))
    (declare (type (simple-array fixnum (256)) counts) (optimize speed))
    (if skipped
        (dotimes (y (length skipped))
          (when (zerop (sbit skipped y))
            (loop for i of-type fixnum from (max start (* y (the fixnum width)))
                    below (min end (* (1+ y) (the fixnum width)))
                  do (incf (aref counts (aref grey i))))))
        (loop for i of-type fixnum from start below end do (incf (aref counts (aref grey i)))))
    counts))

(defun otsu-level (counts)
  "The grey level that best parts the pixels COUNTS counts (GREY-HISTOGRAM)
into dark and light: the one that makes the two groups most unlike (Otsu's
way). Ink is what is darker than the level, so where none would be (the
best parting leaves only the darkest grey on its dark side) and no pixel
lies on the levels just above it, the middle of those levels is taken: on a
picture of black and white alone, 128."
  (let ((total (reduce #'+ counts)) (sum (loop for i below 256 sum (* i (aref counts i))))
        (below 0) (below-sum 0) (best 0) (level 128) (last 128))
    (dotimes (i 256 (if (and (> last level) (loop for k below level always (zerop (aref counts k))))
                        (round (+ level last 2) 2)
                        level))
      (incf below (aref counts i))
      (incf below-sum (* i (aref counts i)))
      (let ((above (- total below)))
        (when (and (plusp below) (plusp above))
          (let* ((dark (/ below-sum below)) (light (/ (- sum below-sum) above))
                 (between (* below above (expt (- dark light) 2))))
            (cond ((> between best) (setf best between level i last i))
                  ((and (= between best) (= last (1- i)) (zerop (aref counts i))) (setf last i)))))))))

(defparameter *band-paper-share* 19/20
  "Where in a row's grey levels, from the darkest, its paper is read
\(PAPER-BANDS): the level this share of the row's pixels across the text
reach or stay under.")

(declaim (inline counted-level))
(defun counted-level (counts wanted &optional (start 0))
  "The least value at or below which WANTED of the values COUNTS counts lie,
a vector whose Kth holds how many are K (of the pixels of a picture, how
many are of grey K), counting from the value START; the last when fewer are
counted."
  (declare (type vector counts) (type fixnum wanted start))
  (let ((seen 0) (last (1- (length counts))))
    (declare (type fixnum seen last))
    (loop for k of-type fixnum from start below last
          do (incf seen (aref counts k))
             (when (>= seen wanted) (return-from counted-level k)))
    last))

(defun counted-fine-middle (counts)
  "The middle of the values COUNTS counts, a vector whose Kth holds how many
are K, told within a step by where it falls among the values of its step:
for distances of grey levels, which a middle in whole levels would read as
0 or 1 alone. NIL for none."
  (let ((n (reduce #'+ counts)) (seen 0))
    (when (plusp n)
      (dotimes (k (length counts))
        (let ((c (aref counts k)))
          (when (and (plusp c) (>= (* 2 (+ seen c)) n))
            (return (float (max 0 (+ k -1/2 (/ (- (/ n 2) seen) c))))))
          (incf seen c))))))

(defun page-level (grey width height)
  "The grey level that parts the ink of the scanned picture GREY (WIDTH by
HEIGHT) from its paper: Otsu's (OTSU-LEVEL), taken again without some
rows. Those rows have paper (read as PAPER-BANDS reads it,
*BAND-PAPER-SHARE*) that falls below the level yet nearer to it than to
the darkest fiftieth of the picture, where there are any. They are rows of
paper darker than the rest, as a band printed again or a shaded row
brings. Left in, they would draw the level up to their paper and leave the
rest of the page read as it would not be without them. Rows that reach the
picture's top or foot are not taken out: they are what lies about the
page. A row of text, however blurred, has paper between its letters, and a
row of a rule or a bar is ink. As two values: the level, and those rows, a
bit for each row of GREY (NIL for none). As a third value, the pixels of the
rows not taken out counted by grey level (GREY-HISTOGRAM)."
  (declare (type grey-pixels grey) (type fixnum width height))
  (let* ((whole (grey-histogram grey))
         (level (otsu-level whole))
         (core (counted-level whole (max 1 (floor (length grey) 50))))
         (counts (make-array 256 :element-type 'fixnum :initial-element 0))
         (skipped (make-array height :element-type 'bit :initial-element 0)))
    (dotimes (y height)
      (fill counts 0)
      (grey-histogram grey :start (* y width) :end (* (1+ y) width) :into counts)
      (when (< (/ (+ core level) 2) (counted-level counts (ceiling (* *band-paper-share* width))) level)
        (setf (sbit skipped y) 1)))
    ;; rows of darker paper at the picture's top or foot are what lies about the page, a table or a scanner's
    ;; lid, and are read as they are
    (loop for y from 0 below height while (= 1 (sbit skipped y)) do (setf (sbit skipped y) 0))
    (loop for y from (1- height) downto 0 while (= 1 (sbit skipped y)) do (setf (sbit skipped y) 0))
    (if (and (find 1 skipped) (find 0 skipped))
        (let ((kept (grey-histogram grey :width width :skipped skipped)))
          (values (otsu-level kept) skipped kept))
        (values level nil whole))))

(defstruct (word-box (:copier nil))
  "A word found in a scanned picture. X0 Y0 X1 Y1 are its pixels (the last
excluded), from the top left. INK is the grey level of the core of its
strokes (MEASURE-WORD). EDGES is how much of it is half-tone, between ink and
paper, for each pixel of ink (a scan's blur, which a crisp print lacks).
PAPER and NOISE are the mean grey of the paper inside its box and how far the
paper strays from that. BASELINE is the row its letters stand on
\(WORD-BASELINE). SLOPE is how far that row falls across its width, for each
pixel across (NIL for a word too short to tell). CUT is true when its line was
cut from lines set so close they touched (SPLIT-LINES), its baseline and turn
then being no measure of where it sits. LONE is true for a mark narrower than
its line is tall, standing apart from the words about it (a figure alone in a
table's cell, an initial, a list's number, a bullet). Its characters are set
beside others for copies, but it is no word set beside its line
\(PICTURE-WORDS). COLUMN is the left edge of the column of the page it was
read in, 0 for a page read whole. FAINT is true for a mark too faint to be
letters whose characters were cut at a level of its own (FAINT-GLYPHS): they
are set beside others for copies, but it is no word."
  x0 y0 x1 y1 (ink 0) (edges 0) (paper 0) (noise 0) (baseline 0) slope cut lone (column 0)
  faint)

(defun ink-runs (counts least gap)
  "The runs of COUNTS (a vector) holding at least LEAST, joined across GAP or
fewer below it, each (START . END)."
  (let ((runs '()) (start nil) (last nil))
    (dotimes (i (length counts))
      (when (>= (aref counts i) least)
        (cond ((and start (<= (- i last) (1+ gap))) (setf last i))
              (t (when start (push (cons start (1+ last)) runs))
                 (setf start i last i)))))
    (when start (push (cons start (1+ last)) runs))
    (nreverse runs)))

(defstruct (glyph (:copier nil))
  "A character of a scanned picture, a piece of letters joined by the scanner's
blur (SPLIT-JOINED), or such letters left whole where no cut is told. X0 Y0 X1
Y1 are its ink's tight box (the last excluded) in the picture's grey levels as
read (not made level, so that a character copied within the picture is found
where it was put). PIXELS are those grey levels from two pixels above and left
of the box to two below and right, WIDTH wide, a cut of its own so that the
picture need not be kept. INK is its pixels of ink. WORD is the WORD-BOX it is
in. PICTURE and PAGE are the picture object and the page index it is on
\(SCAN-PICTURES). INKS and DARKER are what GLYPH-DISTANCE sets it beside others
by, worked out once (GLYPH-MEASURED). CLIPPED is the grey level at or below
which its page's scanner clipped its ink, the darkest any character of its page
reaches, or for one without grain of its own two greys above its own darkest (-1
for none). BARE is true when it has no grain of its own (GRAIN-LEVELS sets
both). SPLIT is NIL for a mark as it was found, :SURE for a piece cut from
letters joined by the blur that is letter-sized, and :UNSURE for a piece or a
mark still wider than letters are (SPLIT-JOINED). TYPICAL is how far the cores
of its page's characters typically stray (GRAIN-LEVELS). SPREAD is how far its
own core strays (GLYPH-CORE-SPREAD, NIL for too small a core). ALIKE is how
alike its picture's characters of the same shape typically are, NIL when its
picture's grain is too faint for them to be set beside others (COPIED-GLYPHS).
COLOUR is the colour of its ink, (RED GREEN BLUE) each 0 to 255, on a picture in
colours, else NIL (GLYPH-INK-COLOUR). CHANNELS is, on a picture in colours whose
red, green and blue differ there, those of the places of PIXELS, a list of three
cuts laid as PIXELS is, else NIL (CHANNEL-CUTS). BLOCKS is how flat its blocks
are at each way a JPEG's block can sit, kept once worked out
\(GLYPH-BLOCK-SCORES). JPEG-CUT is, on a picture kept as a JPEG, the 8-by-8
blocks of that JPEG round it with the JPEG's steps (JPEG-CUT-OF), else NIL."
  pixels width x0 y0 x1 y1 (ink 0) word picture page inks darker (clipped -1) bare split (typical 0) spread alike
  colour channels blocks jpeg-cut)

(declaim (inline glyph-box-width glyph-box-height))

(defun glyph-box-width (glyph)
  "The width of GLYPH's box, in pixels."
  (- (glyph-x1 glyph) (glyph-x0 glyph)))

(defun glyph-box-height (glyph)
  "The height of GLYPH's box, in pixels."
  (- (glyph-y1 glyph) (glyph-y0 glyph)))

(defun glyph-ink-level (glyph h)
  "The grey level halfway from the lightest to the darkest of GLYPH's pixels
over its box and a pixel round it, H rows of it from the pixel above, and how
many of those pixels are darker, as a cons: what GLYPH-DISTANCE sets GLYPH
beside another by when it is the narrower."
  (let* ((pixels (glyph-pixels glyph)) (across (glyph-width glyph)) (w (+ (glyph-box-width glyph) 2))
         (lo 255) (hi 0) (darker 0))
    (declare (type grey-pixels pixels) (type fixnum across w lo hi darker))
    (dotimes (j h)
      (dotimes (i w)
        (let ((g (aref pixels (+ (* (+ 1 j) across) 1 i)))) (setf lo (min lo g) hi (max hi g)))))
    (let ((ink (+ lo (floor (- hi lo) 2))))
      (dotimes (j h) (dotimes (i w) (when (< (aref pixels (+ (* (+ 1 j) across) 1 i)) ink) (incf darker))))
      (cons ink darker))))

(defun glyph-measured (glyph)
  "GLYPH, with what GLYPH-DISTANCE sets it beside others by worked out
once. That is its GLYPH-INK-LEVEL over its box and a pixel round it, with
and without the last row (a character of its shape a pixel shorter or
taller). It also holds how many of its pixels are darker than each
sixteenth of the grey levels. So those darker than any level are told at
once, a few too many at most."
  (let ((h (glyph-box-height glyph))
        (darker (make-array 17 :element-type '(unsigned-byte 32) :initial-element 0)))
    (setf (glyph-inks glyph) (vector (glyph-ink-level glyph (+ h 1)) (glyph-ink-level glyph (+ h 2))))
    (loop for g across (the grey-pixels (glyph-pixels glyph)) do (incf (aref darker (1+ (ash g -4)))))
    (loop for i from 1 to 16 do (incf (aref darker i) (aref darker (1- i))))
    (setf (glyph-darker glyph) darker)
    glyph))

(defun glyph-cut (grey width x0 y0 x1 y1)
  "The grey levels of GREY, WIDTH wide, from two pixels above and left of
X0 Y0 to two below and right of X1 Y1 (the last excluded), as two values:
the cut, and its width."
  (declare (type grey-pixels grey) (type fixnum width x0 y0 x1 y1))
  (let* ((left (- x0 2)) (top (- y0 2)) (across (+ (- x1 x0) 4)) (down (+ (- y1 y0) 4))
         (cut (make-array (* across down) :element-type '(unsigned-byte 8))))
    (dotimes (j down (values cut across))
      (replace cut
               grey
               :start1 (* j across)
               :start2 (+ (* (+ top j) width) left)
               :end2 (+ (* (+ top j) width) left across)))))

(defun word-glyphs (original unruled level slope straight width height x0 top x1 bottom)
  "The characters (GLYPHs) of the word from X0 TOP below X1 BOTTOM of the
picture made level, STRAIGHT (WIDTH by HEIGHT), its lines having fallen
SLOPE for each pixel across in ORIGINAL. Its columns of ink are cut apart
where a column holds none. Each one's rows are found in UNRULED, ORIGINAL
with its rules taken out (WITHOUT-RULES), as ink darker than LEVEL, so that
a frame round a stamp or a line under a word is no part of a character. Its
pixels are cut from ORIGINAL. Those too small to compare (a dot, a comma:
under 6 rows tall, unless twice as wide as tall and 6 columns wide or more,
as a hyphen, a minus sign or a dash is) or too near the picture's edge for
paper round them are left out."
  (declare (type grey-pixels original unruled straight) (type fixnum level width height x0 top x1 bottom))
  (let ((columns (make-array (- x1 x0) :element-type 'fixnum :initial-element 0)) (out '()))
    (loop for y from top below bottom
          do (loop for x from x0 below x1
                   when (< (aref straight (+ (* y width) x)) level) do (incf (aref columns (- x x0)))))
    (dolist (run (ink-runs columns 1 0) out)
      (let* ((gx0 (+ x0 (car run))) (gx1 (+ x0 (cdr run)))
             (fall (list (* slope gx0) (* slope gx1)))
             (from (max 0 (- (floor (+ top (reduce #'min fall))) 2)))
             (to (min height (+ (ceiling (+ bottom (reduce #'max fall))) 2)))
             (y0 nil) (y1 nil) (ink 0))
        (declare (type fixnum ink))
        (loop for y from from below to
              do (loop for x from gx0 below gx1
                       when (< (aref unruled (+ (* y width) x)) level)
                         do (incf ink) (unless y0 (setf y0 y)) (setf y1 (1+ y))))
        (when (and y0 (>= (- gx1 gx0) 3) (>= ink 20)
                   (or (>= (- y1 y0) 6) (and (>= (- y1 y0) 2) (>= (- gx1 gx0) (max 6 (* 2 (- y1 y0))))))
                   (>= gx0 2) (<= (+ gx1 2) width) (>= y0 2) (<= (+ y1 2) height))
          (multiple-value-bind (cut across) (glyph-cut original width gx0 y0 gx1 y1)
            (push (glyph-measured (make-glyph :pixels cut :width across :x0 gx0 :y0 y0 :x1 gx1 :y1 y1 :ink ink))
                  out)))))))

(defun glyphs-outside (glyphs others &key apart)
  "Those of GLYPHS, characters of a picture, not read already among OTHERS:
whose boxes overlap OTHERS' by less than half their own, and hold less than
half of any one of OTHERS' box. With APART, each of GLYPHS kept is one of
OTHERS for those after it, as where one character was cut from two marks."
  (let ((cells (make-hash-table)))
    (labels ((area (g) (* (glyph-box-width g) (glyph-box-height g)))
             (each-cell (g fn)
               ;; the cells of 64 by 64 pixels G's box touches
               (loop for cy from (ash (glyph-y0 g) -6) to (ash (1- (glyph-y1 g)) -6)
                     do (loop for cx from (ash (glyph-x0 g) -6) to (ash (1- (glyph-x1 g)) -6)
                              do (funcall fn (+ (ash cy 16) cx)))))
             (add (g) (each-cell g (lambda (cell) (push g (gethash cell cells)))))
             (overlap (a b)
               (* (max 0 (- (min (glyph-x1 a) (glyph-x1 b)) (max (glyph-x0 a) (glyph-x0 b))))
                  (max 0 (- (min (glyph-y1 a) (glyph-y1 b)) (max (glyph-y0 a) (glyph-y0 b)))))))
      (mapc #'add others)
      ;; in order, each kept glyph added before the next is tried
      (loop for g in glyphs
            unless (let ((near '()) (in 0))
                     (each-cell g (lambda (cell) (dolist (o (gethash cell cells)) (pushnew o near :test #'eq))))
                     (or (loop for o in near
                               for both = (overlap g o)
                               do (incf in both)
                               thereis (>= (* 2 both) (area o)))
                         (>= (* 2 in) (area g))))
              collect (progn (when apart (add g)) g)))))

(defun faint-glyphs (marks original unruled straight slope width height paper level core)
  "The characters of MARKS, marks of a scanned picture too faint to be letters,
each cut at a level of its own (WORD-GLYPHS): as far from the mark's paper
towards its ink as LEVEL, the grey parting the page's ink from its PAPER, lies
from that paper towards CORE, its darkest ink. So a character of the page made
lighter by a constant is cut as its source is and its copies are found. Only
marks 6 rows tall or more whose ink lies as far from their paper as LEVEL lies
from PAPER are cut; each character is told its mark, which is marked FAINT. The
mark is widened to the columns of ink at its own level beside it, as far as its
line is tall: the lighter edges of its characters fall outside the mark as read
at LEVEL. ORIGINAL, UNRULED, STRAIGHT, SLOPE, WIDTH and HEIGHT are as
WORD-GLYPHS takes them; none when MARKS are more than *SCAN-WORDS-MOST*."
  (when (and (<= (length marks) *scan-words-most*) (< core level paper))
    (loop for mark in marks
          for ink = (word-box-ink mark)
          for own = (max paper (word-box-paper mark))
          when (and (>= (- (word-box-y1 mark) (word-box-y0 mark)) 6) (>= (- own ink) (- paper level)))
            append (let* ((at (round (- own (* (- own ink) (/ (- paper level) (- paper core))))))
                          (top (word-box-y0 mark)) (bottom (word-box-y1 mark))
                          (reach (- bottom top)))
                     (labels ((inked-p (x)
                                (loop for y from top below bottom thereis (< (aref straight (+ (* y width) x)) at)))
                              (edge (from step)
                                ;; the last column of ink at AT next to FROM, STEP by STEP, as far as the line is tall
                                (loop for x = from then (+ x step)
                                      for next = (+ x step)
                                      while (and (< -1 next width) (< (abs (- next from)) reach) (inked-p next))
                                      finally (return x))))
                       (setf (word-box-faint mark) t)
                       (mapc (lambda (g) (setf (glyph-word g) mark))
                             (word-glyphs original unruled at slope straight width height
                                          (edge (word-box-x0 mark) -1) top (1+ (edge (1- (word-box-x1 mark)) 1))
                                          bottom)))))))

(defun glyph-piece (glyph from to level split)
  "The piece of GLYPH between its box's columns FROM and TO (from its box's
left, TO excluded), as a GLYPH of its own marked SPLIT. Its rows are those
of GLYPH's box holding ink darker than LEVEL in those columns, and its
pixels are cut from GLYPH's own with two pixels round it. It is NIL when it
is too small to compare, as WORD-GLYPHS leaves such marks out."
  (let* ((pixels (glyph-pixels glyph)) (across (glyph-width glyph))
         (h (glyph-box-height glyph)) (top nil) (bottom nil) (ink 0))
    (declare (type grey-pixels pixels) (type fixnum across h ink))
    (dotimes (j h)
      (loop for i from from below to
            when (< (aref pixels (+ (* (+ 2 j) across) 2 i)) level)
              do (incf ink) (unless top (setf top j)) (setf bottom (1+ j))))
    (when (and top (>= (- to from) 3) (>= (- bottom top) 6) (>= ink 20))
      (multiple-value-bind (cut width) (glyph-cut pixels across (+ 2 from) (+ 2 top) (+ 2 to) (+ 2 bottom))
        (glyph-measured (make-glyph :pixels cut :width width :ink ink :split split :word (glyph-word glyph)
                                    :x0 (+ (glyph-x0 glyph) from) :y0 (+ (glyph-y0 glyph) top)
                                    :x1 (+ (glyph-x0 glyph) to) :y1 (+ (glyph-y0 glyph) bottom)))))))

(defun upper-height (glyphs)
  "How tall the taller characters of GLYPHS are: capitals, figures and the
letters that rise above the others (b, d, l). It is the height a quarter of
them reach or pass, however many commas, dots and bits of rules the page also
holds. Or, when more, it is how far the lines of their words reach above
their baselines, the middle over the words. That holds for a page whose
letters are mostly small ones, where fewer than a quarter rise, as text set
in a book face often is. Nearly every line has a capital, a figure or a tall
letter in it, and the middle is told by many lines, not by the few a rule or
a frame makes taller. That reach is taken as far as eight fifths of the
quarter's height, no more: in the faces measured the letters that rise stand
1.3 to 1.5 times as tall as the small ones, and a page whose lines run
together with marks above them would reach further. NIL for no GLYPHS."
  (let ((heights (sort (mapcar (lambda (g) (glyph-box-height g)) glyphs) #'>))
        (rising (let ((seen (make-hash-table :test 'eq)))
                  (loop for g in glyphs
                        for word = (glyph-word g)
                        when (and word (not (word-box-cut word)) (not (gethash word seen)))
                          collect (progn (setf (gethash word seen) t)
                                         (- (word-box-baseline word) (word-box-y0 word)))))))
    (and heights
         (let ((quarter (nth (floor (length heights) 4) heights)))
           (max quarter (min (if rising (floor (median-of rising)) 0) (floor (* 8 quarter) 5)))))))

(defun typical-width (glyphs)
  "How wide a character of GLYPHS typically is: the middle width of those
no wider than they are tall. Nearly every letter is so and letters joined
by the blur seldom are, so a page set so tight that most of its letters
touch still gives the width of one. It is the middle of them all when
none is so, and NIL for no GLYPHS."
  (flet ((width (g) (glyph-box-width g)))
    (median-of (mapcar #'width
                       (or (remove-if (lambda (g) (> (width g) (glyph-box-height g))) glyphs) glyphs)))))

;;; Letters joined by the blur
;;;
;;; A scanner's blur fills the gap between two letters set close with
;;; half-tones, so that their ink runs together and no column of paper parts
;;; them; but where one letter ends and the next begins, a column holds none of
;;; a stroke's core, only the half-tones the blur spread there. Letters touch
;;; over a few rows, where their serifs or curves come near, while the
;;; half-toned edge of a stroke runs its whole height. At a small size the
;;; hairline of a wide letter (the arch of an m) may not be as dark as a core,
;;; and the letter is cut there too, into pieces each compared as any
;;; character is. Half as wide again as a typical character parts no letter
;;; from a pair: wide letters are cut only where they have a neck, and two
;;; narrow letters run together are left whole and compared as one mark, in
;;; which honest prints still differ. A piece told a copy by its likeness alone
;;; is worth a look at most, the same letters cut at the same neck being nearer
;;; each other than prints of a letter are; pieces the same pixel for pixel are
;;; told as any characters are, wherever the cut falls.

(defun split-joined (glyphs level deep)
  "GLYPHS, the characters of a scanned page, with marks of letters joined by the
scanner's blur cut into letter-sized pieces (GLYPH-SPLIT), each in the place of
the mark it was cut from. A mark more than half as wide again as the page's
typical character (TYPICAL-WIDTH) is cut at a neck: of its columns holding no
pixel as dark as DEEP (halfway between the darkest of the page's ink and LEVEL,
the grey that parts ink from paper) and ink in no more than a third of its
rows, the one holding the least ink, with half a typical character's width (3
pixels at least) left on either side; each side is cut again while it is still
that wide. A piece as wide as a letter is :SURE; one still half as wide again
as a typical character, and a mark that wide with no neck, is :UNSURE. The cut
column itself is in no piece's box, but in the paper about each."
  (let ((typical (typical-width glyphs)))
    (if (null typical)
        glyphs
        (loop for g in glyphs
              for w = (glyph-box-width g)
              if (> w (* 3/2 typical))
                append (let* ((pixels (glyph-pixels g)) (across (glyph-width g))
                              (h (glyph-box-height g))
                              (mass (make-array w :element-type 'fixnum :initial-element 0))
                              (inked (make-array w :element-type 'fixnum :initial-element 0))
                              (cored (make-array w :element-type 'bit :initial-element 0))
                              (side (max 3 (ceiling typical 2))) (pieces '()))
                         (declare (type grey-pixels pixels) (type fixnum across h))
                         (dotimes (j h)
                           (dotimes (i w)
                             (let ((p (aref pixels (+ (* (+ 2 j) across) 2 i))))
                               (when (< p level) (incf (aref mass i) (- level p)) (incf (aref inked i)))
                               (when (<= p deep) (setf (aref cored i) 1)))))
                         (labels ((cut (from to)
                                    ;; the neck of least ink, or the piece as it is
                                    (let ((best nil))
                                      (when (> (- to from) (* 3/2 typical))
                                        (loop for c from (+ from side) below (- to side)
                                              when (and (zerop (aref cored c)) (<= (* 3 (aref inked c)) h)
                                                        (or (null best) (< (aref mass c) (aref mass best))))
                                                do (setf best c)))
                                      (if best
                                          (progn (cut from best) (cut (1+ best) to))
                                          (push (cons from to) pieces)))))
                           (cut 0 w))
                         (if (cdr pieces)
                             (loop for (from . to) in (nreverse pieces)
                                   for piece = (glyph-piece g from to level
                                                            (if (> (- to from) (* 3/2 typical)) :unsure :sure))
                                   when piece collect piece)
                             (progn (setf (glyph-split g) :unsure) (list g))))
              else collect g))))

(defun page-tilt (grey width height level &optional (inked (count-if (lambda (g) (< g level)) grey)))
  "How far the lines of the scanned picture GREY (WIDTH by HEIGHT, ink darker
than LEVEL, INKED pixels of it) fall for each pixel across. It is the slope at
which its ink, summed along rows of that slope, is heaped most sharply into
lines. Slopes are tried from -3 to 3 degrees by quarters and then by fiftieths
of a degree about the best. Of slopes alike, the levellest is taken, for rows
heaped alike at slopes too slight to move a line a whole row across the
picture."
  (declare (type grey-pixels grey) (type fixnum width height level inked))
  (let* ((step (max 1 (floor inked 200000)))
         (n (floor inked step))
         ;; every STEP-th pixel of ink, its column and its row
         (xs (make-array n :element-type 'fixnum)) (ys (make-array n :element-type 'fixnum))
         (bins (make-array (+ height (* 2 width)) :element-type 'fixnum)))
    (declare (type fixnum inked step n))
    (let ((k 0) (i 0))
      (declare (type fixnum k i))
      (dotimes (y height)
        (dotimes (x width)
          (when (and (< (aref grey (+ (* y width) x)) level) (zerop (mod (incf k) step)) (< i n))
            (setf (aref xs i) x (aref ys i) y)
            (incf i)))))
    (flet ((sharpness (degrees)
             (let ((slope (tan (* (float degrees 1d0) (/ pi 180)))) (sum 0))
               (declare (type double-float slope) (type fixnum sum) (optimize speed))
               (fill bins 0)
               (dotimes (i n)
                 (let ((k (+ width (the fixnum (round (- (float (aref ys i) 1d0) (* slope (float (aref xs i) 1d0))))))))
                   (declare (type fixnum k))
                   (when (< -1 k (length bins)) (incf (aref bins k)))))
               (loop for c of-type fixnum across bins do (incf sum (* c c)))
               sum)))
      (let* ((coarse (loop with best = 0 and most = -1
                           for d from -3 to 3 by 1/4
                           do (let ((v (sharpness d)))
                                (when (or (> v most) (and (= v most) (< (abs d) (abs best)))) (setf most v best d)))
                           finally (return best)))
             (fine (loop with best = coarse and most = -1
                         for d from (- coarse 1/4) to (+ coarse 1/4) by 1/50
                         do (let ((v (sharpness d)))
                              (when (or (> v most) (and (= v most) (< (abs d) (abs best)))) (setf most v best d)))
                         finally (return best))))
        (tan (* fine (/ pi 180)))))))

(defun straightened (grey width height slope paper)
  "GREY (WIDTH by HEIGHT) with its lines falling SLOPE pixels for each pixel
across made level: each column moved up by its share of the fall, a fraction
of a row blended from the two rows about it, so that no step is made where
none was; where nothing was, PAPER."
  (declare (type grey-pixels grey) (type fixnum width height paper))
  (let ((out (make-array (* width height) :element-type '(unsigned-byte 8)))
        (slope (float slope 1d0)))
    (declare (type double-float slope))
    (dotimes (x width out)
      (let* ((shift (* slope x)) (whole (floor shift)) (part (- shift whole)) (rest (- 1d0 part)))
        (declare (type double-float shift part rest) (type fixnum whole))
        (flet ((at (row) (if (< -1 row height) (aref grey (+ (* row width) x)) paper)))
          (declare (inline at))
          (dotimes (y height)
            (let ((from (+ y whole)))
              (declare (type fixnum from))
              (setf (aref out (+ (* y width) x))
                    (round (+ (* rest (at from)) (* part (at (1+ from)))))))))))))

(defun page-columns (grey width height level)
  "The columns of text of the picture GREY (WIDTH by HEIGHT, its rules
taken out, ink darker than LEVEL), as runs (LEFT . RIGHT) of its columns
of pixels: the page parted at each gutter of paper running down it. A
gutter is a run of columns holding ink in no more than a hundredth of the
rows, a sixtieth of the page wide and 12 pixels at least, between a sixth
and five sixths of the way across, with ink on either side. The whole page
is taken when there is none."
  (let* ((counts (make-array width :element-type 'fixnum :initial-element 0))
         (least (max 12 (floor width 60))) (most (floor height 100)) (cuts '()))
    (dotimes (y height)
      (let ((at (* y width)))
        (dotimes (x width) (when (< (aref grey (+ at x)) level) (incf (aref counts x))))))
    (let ((total (reduce #'+ counts)) (start nil))
      (loop for x from 0 to width
            do (if (and (< x width) (<= (aref counts x) most))
                   (unless start (setf start x))
                   (when start
                     (when (and (>= (- x start) least) (> start (floor width 6)) (< x (floor (* 5 width) 6))
                                (> (* 5 (loop for k below start sum (aref counts k))) total)
                                (> (* 5 (loop for k from x below width sum (aref counts k))) total))
                       (push (floor (+ start x) 2) cuts))
                     (setf start nil)))))
    (loop for (from to) on (cons 0 (append (nreverse cuts) (list width))) while to
          collect (cons from to))))

(defun line-cores (counts top bottom)
  "The cores of small letters in the band of rows TOP to BOTTOM of COUNTS
\(each row's count of ink), as runs (START . END) of the band's own rows:
runs of rows holding a third of the ink of the band's inkier rows (a
quarter of its rows that hold ink having that much or more). Each run is
at least two fifths as tall as the band's tall runs (a quarter of its runs
being as tall or taller), so that a mark running across several lines,
such as a signature, does not hide the cores of the others. That third is
the least ink a core's rows hold."
  (let* ((inked (sort (loop for y from top below bottom when (plusp (aref counts y)) collect (aref counts y)) #'>))
         (core (max 1 (if inked (floor (nth (floor (length inked) 4) inked) 3) 1)))
         (zones (ink-runs (subseq counts top bottom) core 1))
         (heights (sort (mapcar (lambda (z) (- (cdr z) (car z))) zones) #'>))
         (tall (if heights (nth (floor (length heights) 4) heights) 0)))
    (values (remove-if (lambda (z) (< (* 5 (- (cdr z) (car z))) (* 2 tall))) zones) core)))

(defun split-lines (rows bands)
  "The lines of a picture, as BANDS (each (TOP . BOTTOM), the runs of
ROWS, each row's count of ink, that hold ink) cut where lines set close
touch: as four values, the lines, those of them made by cutting, the bands
left unread, and how tall the page's bands of one line typically are (NIL
when that cannot be told). In every line most ink lies in the band of
its small letters, between the baseline and the top of an x; above and
below it only ascenders and descenders reach, and where lines are set so
close that those of one touch those of the next, two lines run into one
band. A band is cut only when it is clearly taller than one line. It must
be more than half again as tall as the page's bands of one line (those
holding one core, LINE-CORES; or, where no band holds one, the middle
distance between cores). So a row of figures, whose top and bottom strokes
are inkier than their middle, is never cut through. Such a band is cut
between two cores at the row of least ink, measured against the band's own
ink, where that row holds no more than half of the least a core's rows
hold: there only the ascenders and descenders of two lines meet. Where the
strokes of two lines overlap more, or a mark such as a signature runs
across them, the two are left together, and a band still holding two cores
and too tall to be a line is left unread on its own, the rest of the page
read."
  (let* ((cored (mapcar (lambda (band) (multiple-value-list (line-cores rows (car band) (cdr band)))) bands))
         (single (loop for band in bands for (zones) in cored
                       when (null (cdr zones)) collect (- (cdr band) (car band))))
         (typical (if (>= (length single) 3)
                      (median-of single)
                      (median-of (loop for band in bands for (zones) in cored
                                       append (loop for (a b) on zones while b collect (- (car b) (car a)))))))
         (out '()) (made '()) (left '()))
    (loop for band in bands for (zones core) in cored
          do (destructuring-bind (top . bottom) band
               (if (and typical (cdr zones) (> (* 2 (- bottom top)) (* 3 typical)))
                   (let ((from top) (cores 1) (pieces '()))
                     (flet ((piece (to)
                              (if (and (> cores 1) (> (* 2 (- to from)) (* 3 typical)))
                                  (push (cons from to) left)
                                  (push (cons from to) pieces))))
                       (loop for (a b) on zones while b
                             do (let ((cut (loop with best = (cdr a)
                                                 for y from (cdr a) below (car b)
                                                 when (< (aref rows (+ top y)) (aref rows (+ top best)))
                                                 do (setf best y)
                                                 finally (return best))))
                                  (if (<= (* 2 (aref rows (+ top cut))) core)
                                      (progn (piece (+ top cut)) (setf from (+ top cut 1) cores 1))
                                      (incf cores))))
                       (piece bottom))
                     (dolist (piece (nreverse pieces))
                       (push piece out)
                       (unless (equal piece band) (push piece made))))
                   (push band out))))
    (values (nreverse out) made (nreverse left) typical)))

(defun band-lines (picture width height level left right band typical)
  "The lines of BAND, rows (TOP . BOTTOM) of PICTURE (WIDTH by HEIGHT, ink
darker than LEVEL) between columns LEFT and RIGHT, too tall to be one line,
read apart in its pieces across: the runs of its columns holding ink, parted
by paper running down it as wide as TYPICAL, the height of the page's lines
of one line, or wider. So a logo, a seal or a signature beside a few lines
of text, whose ink joins their rows into one band, is read apart from them.
Each piece's lines are found as the page's are (SPLIT-LINES). As three
values: the lines, each (LEFT RIGHT TOP . BOTTOM), those of them made by
cutting, and how many bands of them were left unread. NIL when no piece
holds more than one line: a heading's words parted by wide spaces, or a
band no gap parts, are read as they were."
  (declare (type grey-pixels picture) (type fixnum width height level left right))
  (destructuring-bind (top . bottom) band
    (let ((columns (make-array (- right left) :element-type 'fixnum :initial-element 0)))
      (loop for y from top below bottom
            do (let ((at (* y width)))
                 (loop for x from left below right
                       when (< (aref picture (+ at x)) level) do (incf (aref columns (- x left))))))
      (let ((pieces (ink-runs columns 1 (1- (max 2 (round typical))))))
        (when (cdr pieces)
          (let ((placed '()) (made '()) (unread 0) (lines 0))
            (loop for (from . to) in pieces
                  for x0 = (+ left from) and x1 = (+ left to)
                  do (let ((rows (make-array height :element-type 'fixnum :initial-element 0)))
                       (loop for y from top below bottom
                             do (let ((at (* y width)))
                                  (loop for x from x0 below x1
                                        when (< (aref picture (+ at x)) level) do (incf (aref rows y)))))
                       (multiple-value-bind (found cut left-unread)
                           (split-lines rows (ink-runs rows (max 2 (floor (- x1 x0) 500)) 1))
                         (incf unread (length left-unread))
                         (incf lines (length found))
                         (setf made (append cut made))
                         (dolist (line found) (push (list* x0 x1 line) placed)))))
            (when (> lines (length pieces))
              (values (nreverse placed) made unread))))))))

(defun without-rules (grey width height level paper &key (slanted t))
  "GREY (WIDTH by HEIGHT) with its rules taken out, PAPER where they were, as
two values: the copy, and how many pixels of ink of rules it took out. A rule is
a run of ink (darker than LEVEL) straight across or down longer than a letter
can be, a twentieth of the picture's height and 80 pixels at least (a table's
borders, a line to sign on, an underline), so that words are not run together
with them. It is one unbroken, or one a pixel wide whose grey the scanner left
lighter here and there, broken by gaps of 6 pixels or less, with ink along four
fifths of it. And it is thin: paper 3 pixels to both sides of it along half its
length, and to one side along nine tenths (figures set against a rule touch it
on one side; a row of letters is crossed by their strokes, and so is never so).
Or it is one inked along nine tenths of it, as no row through letters is, though
figures set close in a cell touch it on both sides. A rule down the page need
not be thin, figures in narrow cells touching it on both sides, but it must be
inked along nine tenths of its length: letters standing one over another in
lines set close leave more paper between them than that. A run unbroken
across is taken out whatever lies beside it, so a filled box or a bar over
words wider than a rule goes too, its rows then read as paper; a band of
colour or a thick border would otherwise run the lines round it together.
With SLANTED, the default, rules traced at a slant are taken out too
\(WITHOUT-SLANTED-RULES). GREY is not changed."
  (declare (type grey-pixels grey) (type fixnum width height level))
  (let ((out (copy-seq grey)) (longest (max 80 (floor height 20))) (taken 0))
    (declare (type grey-pixels out) (type fixnum longest taken))
    (labels ((at (along across horizontal)
               (if horizontal (+ (* across width) along) (+ (* along width) across)))
             (ink-p (along across horizontal)
               (< (aref grey (at along across horizontal)) level))
             (thin-p (from to across horizontal span)
               ;; paper 3 pixels to both sides along half the run's ink, and to one side along nine tenths
               (let ((inked 0) (both 0) (either 0))
                 (declare (type fixnum inked both either))
                 (loop for k from from below to
                       when (ink-p k across horizontal)
                         do (incf inked)
                            (when (and (>= (- across 3) 0) (< (+ across 3) span))
                              (let ((before (not (ink-p k (- across 3) horizontal)))
                                    (after (not (ink-p k (+ across 3) horizontal))))
                                (when (and before after) (incf both))
                                (when (or before after) (incf either)))))
                 (and (>= (* 5 inked) (* 4 (- to from)))
                      ;; down the page, nine tenths: strokes of letters one over another in lines set close are not
                      (or horizontal (>= (* 10 inked) (* 9 (- to from))))
                      ;; down a page, a run that long, so little broken, is a rule even where figures touch it on both
                      ;; sides: the lines of text are parted by more than such gaps
                      (or (not horizontal) (>= (* 10 inked) (* 9 (- to from)))
                          (and (>= (* 2 both) inked) (>= (* 10 either) (* 9 inked)))))))
             (take (from to across horizontal)
               (loop for k from from below to
                     when (and (ink-p k across horizontal) (/= (aref out (at k across horizontal)) paper))
                       do (incf taken) (setf (aref out (at k across horizontal)) paper)))
             (sweep (length span horizontal)
               (dotimes (across span)
                 (let ((start nil) (bridged nil) (last nil))
                   (loop for k from 0 to length
                         do (if (and (< k length) (ink-p k across horizontal))
                                (progn (unless start (setf start k))
                                       (unless bridged (setf bridged k))
                                       (setf last k))
                                (progn
                                  (when start
                                    (when (> (- k start) longest)
                                      (take start k across horizontal))
                                    (setf start nil))
                                  ;; a run broken by gaps of 6 pixels or less goes on
                                  (when (and bridged (or (>= k length) (> (- k last) 6)))
                                    (when (and (> (- (1+ last) bridged) longest)
                                               (thin-p bridged (1+ last) across horizontal span))
                                      (take bridged (1+ last) across horizontal))
                                    (setf bridged nil)))))))))
      (sweep width height t)
      (sweep height width nil)
      (when slanted (incf taken (without-slanted-rules grey out width height level paper longest)))
      (values out taken))))

(defparameter *rule-breadth* 4
  "How many pixels across a rule may be where it is taken out at a slant
\(WITHOUT-SLANTED-RULES): ink broader than that there is a stroke crossing
or touching the rule, and is left whole.")

(defvar *trace-scratch* nil
  "Where the pictures of a file being read keep the array the slanted rules
are traced in, from page to page (TRACE-PIXELS): a cons whose car is the
array, bound while a file's scanned pictures are read (SCAN-PICTURES), else
NIL, the array made afresh.")

(defun trace-pixels (size)
  "An array of SIZE two-bit elements or more to trace slanted rules in,
reused from the last picture of the file being read when it is as large,
else made (*TRACE-SCRATCH*); its contents are what the last use left."
  (let ((kept (car *trace-scratch*)))
    (if (and kept (>= (length kept) size))
        kept
        (let ((made (make-array size :element-type '(unsigned-byte 2))))
          (when *trace-scratch* (setf (car *trace-scratch*) made))
          made))))

(defun without-slanted-rules (grey out width height level paper longest &optional changed)
  "OUT, GREY (WIDTH by HEIGHT) as WITHOUT-RULES has left it, with the
rules that slant taken out too, PAPER where they were; how many pixels of
ink it took out. A rule photographed at a slant or bowed runs along a row
for a while and then steps to the next. A path of ink (darker than LEVEL)
across the page, or down it, goes on from each pixel to the next column
\(or row) in the same row or one beside it, LONGEST pixels or more. Every
pixel of it has paper 3 pixels to one side of it at least, and half of
them have paper 3 pixels to both sides. Such a path is a rule. A line of
letters is crossed by their strokes and parted by the paper between them,
and is never so. The rule is taken out across its breadth, but where a
stroke crosses or touches it (the ink straight across it there broader
than *RULE-BREADTH*) it is left, so that letters set on a rule stay whole."
  (declare (type grey-pixels grey out) (type fixnum width height level paper longest) (optimize speed))
  (let ((from (trace-pixels (* width height))) (taken 0))
    (declare (type (simple-array (unsigned-byte 2) (*)) from) (type fixnum taken))
    (flet ((trace-rules (length span along-step across-step)
             ;; ALONG the way a rule runs, ACROSS the way it steps; a pixel's place is ALONG times
             ;; ALONG-STEP and ACROSS times ACROSS-STEP
             (declare (type fixnum length span along-step across-step))
             (let ((before-length (make-array span :element-type 'fixnum :initial-element 0))
                   (before-thin (make-array span :element-type 'fixnum :initial-element 0))
                   (now-length (make-array span :element-type 'fixnum :initial-element 0))
                   (now-thin (make-array span :element-type 'fixnum :initial-element 0))
                   (reach (* 3 across-step)))
               (declare (type (simple-array fixnum (*)) before-length before-thin now-length now-thin)
                        (type fixnum reach))
               (fill from 0 :end (* width height))
               (dotimes (along length)
                 (let ((base (* along along-step)))
                   (declare (type fixnum base))
                   (dotimes (across span)
                     (let ((i (+ base (* across across-step))))
                       (declare (type fixnum i))
                       (if (>= (aref grey i) level)
                           (setf (aref now-length across) 0 (aref now-thin across) 0)
                           (let ((above (or (< across 3) (>= (aref grey (- i reach)) level)))
                                 (below (or (>= (+ across 3) span) (>= (aref grey (+ i reach)) level))))
                             (if (not (or above below))
                                 (setf (aref now-length across) 0 (aref now-thin across) 0)
                                 ;; the longest path reaching it from the line before, the same row first
                                 (let ((best 0) (thin 0) (way 0))
                                   (declare (type fixnum best thin) (type (integer 0 3) way))
                                   (when (plusp along)
                                     (when (> (aref before-length across) best)
                                       (setf best (aref before-length across) thin (aref before-thin across) way 2))
                                     (when (and (plusp across) (> (aref before-length (1- across)) best))
                                       (setf best (aref before-length (1- across))
                                             thin (aref before-thin (1- across))
                                             way 1))
                                     (when (and (< (1+ across) span) (> (aref before-length (1+ across)) best))
                                       (setf best (aref before-length (1+ across))
                                             thin (aref before-thin (1+ across))
                                             way 3)))
                                   (let ((now (1+ best)) (now-thin-here (+ thin (if (and above below) 1 0))))
                                     (declare (type fixnum now now-thin-here))
                                     (setf (aref now-length across) now
                                           (aref now-thin across) now-thin-here
                                           (aref from i) way)
                                     ;; long enough and thin enough: the path back to its start is a rule
                                     (when (and (>= now longest) (>= (* 2 now-thin-here) now))
                                       (let ((a along) (c across))
                                         (declare (type fixnum a c))
                                         (loop
                                           (let ((k (+ (* a along-step) (* c across-step))))
                                             (declare (type fixnum k))
                                             ;; the rule's breadth here, the ink straight across it; where that is
                                             ;; more than a rule's, a stroke crosses or touches it, and is left whole
                                             (let ((first c) (last c))
                                               (declare (type fixnum first last))
                                               (loop while (and (plusp first) (< (- c first) *rule-breadth*)
                                                                (< (aref grey (- k (* (- c (1- first)) across-step)))
                                                                   level))
                                                     do (decf first))
                                               (loop while (and (< (1+ last) span) (< (- last c) *rule-breadth*)
                                                                (< (aref grey (+ k (* (- (1+ last) c) across-step)))
                                                                   level))
                                                     do (incf last))
                                               (when (< (- last first) *rule-breadth*)
                                                 (loop for e fixnum from first to last
                                                       for j fixnum = (+ k (* (- e c) across-step))
                                                       do (when (/= (aref out j) paper)
                                                            (when (< (aref grey j) level) (incf taken))
                                                            (when changed
                                                              (vector-push-extend (+ (* j 256) (aref out j)) changed))
                                                            (setf (aref out j) paper)))))
                                             (let ((w (aref from k)))
                                               (when (zerop w) (return))
                                               (setf (aref from k) 0)
                                               (decf a) (incf c (- w 2)))))))))))))))
                 (rotatef before-length now-length)
                 (rotatef before-thin now-thin)))))
      (trace-rules width height 1 width)
      (trace-rules height width width 1))
    taken))

(defun changed-from (changed place)
  "Where in CHANGED, pixels each kept as its place times 256 plus its grey
level and sorted, the first pixel at PLACE or after it lies (the length of
CHANGED when none does)."
  (declare (type (simple-array fixnum (*)) changed) (type fixnum place))
  (let ((key (* place 256)))
    (declare (type fixnum key))
    (bisect (middle 0 (length changed)) (< (aref changed middle) key))))

(defparameter *scan-words-most* 20000
  "The most words a scanned picture may hold to be read as a page of text,
marks standing alone and marks too faint to be letters counted with them: a
page holds a few hundred, and a picture of more is no page of text but
something made to keep the examination busy.")

(defparameter *scan-characters-most* 40000
  "The most characters of a scanned picture set beside others for copies
\(COPIED-GLYPHS); a picture of more has none set beside them. A bound of
the work, not of judgement: a page of small print holds some 5,000
characters.")

(defparameter *scan-read-least* 1/2
  "The least part of the characters a scanned page is reckoned to hold (its
ink over its characters' middle ink) that may be judged before the report
says how few were. The reckoning strays. Honest pages of small print
scanned at 200 dots an inch are read at three fifths of it, and pages of
ordinary print at four fifths to all of it. A page on which a band of lines
run together was left unread is named whatever part was read.")

(defparameter *scan-characters-in-all* 300000
  "The most characters of all the scanned pictures of a file set beside
others for copies; the pictures past them have none set beside them. A
bound of the work, not of judgement: some sixty pages of small print.")

(defstruct (picture-reading (:copier nil) (:predicate nil))
  "The words of a scanned picture read (PICTURE-WORDS). WORDS is the words
\(WORD-BOX) and TILT the slope the page's lines fall by for each pixel across
\(PAGE-TILT). GLYPHS is the words' characters (WORD-GLYPHS) and those of the
marks standing alone, those joined by the blur cut apart (SPLIT-JOINED). PAPER
is how far its blank paper strays and PAPER-GRAIN how far it strays pixel by
pixel (BLANK-PAPER-NOISE), RULED whether it was drawn on a grid (RULED-GRID-P),
RULES how many pixels of rules were taken out of it (WITHOUT-RULES), INK how
many pixels of ink are left once they are, and TALL-BANDS how many bands of rows
were too tall to be lines and left unread."
  words tilt glyphs paper paper-grain ruled rules ink tall-bands)

(defun paper-grey (counts level)
  "The grey of a scanned page's paper: the middle grey of its pixels lighter
than LEVEL, COUNTS its pixels counted by grey level (GREY-HISTOGRAM)."
  (counted-level counts (floor (loop for g from level below 256 sum (aref counts g)) 2) level))

(defun core-grey (counts level)
  "The grey of the core of a scanned page's ink: the grey below which the
darkest fiftieth of its pixels darker than LEVEL lie, COUNTS its pixels
counted by grey level (GREY-HISTOGRAM); 0 when it counts none."
  (if (some #'plusp counts)
      (counted-level counts (max 1 (floor (loop for g below level sum (aref counts g)) 50)))
      0))

(defun picture-lines (measured rows width height level slanted)
  "The lines of text of the level picture MEASURED, WIDTH by HEIGHT, its ink
darker than LEVEL and ROWS its ink counted row by row, as three values: each
line as (LEFT RIGHT TOP . BOTTOM), from the top down; how many bands were left
unread; and the lines made by cutting (SPLIT-LINES). Lines are found across the
page; where that leaves bands unread, in each column of the page apart
\(PAGE-COLUMNS) instead when that leaves fewer unread. SLANTED, as
PICTURE-WORDS makes it, puts the rules at a slant back into MEASURED while its
columns are read, and takes them out again."
  (declare (type grey-pixels measured) (type fixnum width height level))
  (flet ((lines-of (columns)
           ;; each line as (LEFT RIGHT TOP . BOTTOM), how many bands were left unread, and the lines made by
           ;; cutting
           (let ((placed '()) (unread 0) (made '()))
             (loop for (left . right) in columns
                   for column-rows = (if (and (zerop left) (= right width))
                                         rows
                                         (let ((c (make-array height :element-type 'fixnum :initial-element 0)))
                                           (dotimes (y height c)
                                             (loop for x from left below right
                                                   when (< (aref measured (+ (* y width) x)) level)
                                                   do (incf (aref c y))))))
                   do (multiple-value-bind (lines cut left-unread typical)
                          (split-lines column-rows (ink-runs column-rows (max 2 (floor (- right left) 500)) 1))
                        (setf made (append cut made))
                        ;; a band too tall to be one line, left unread or read as one, read in pieces across;
                        ;; the bands from the top down, those left unread among them
                        (flet ((place (band unread-p)
                                 (destructuring-bind (&optional in-pieces cut-pieces unread-pieces)
                                     (and typical (> (* 2 (- (cdr band) (car band))) (* 3 typical))
                                          (multiple-value-list
                                           (band-lines measured width height level left right band typical)))
                                   (cond (in-pieces
                                          (setf placed (revappend in-pieces placed)
                                                made (append cut-pieces made)
                                                unread (+ unread unread-pieces)))
                                         (unread-p (incf unread))
                                         (t (when (> (- (cdr band) (car band)) (floor height 8)) (incf unread))
                                            (push (list* left right band) placed))))))
                          (loop for (band . unread-p)
                                  in (sort (nconc (mapcar (lambda (b) (cons b t)) left-unread)
                                                  (mapcar (lambda (b) (cons b nil)) lines))
                                           #'< :key #'caar)
                                do (place band unread-p)))))
             (values (nreverse placed) unread made))))
    (multiple-value-bind (placed unread made) (lines-of (list (cons 0 width)))
      (let ((columns (and (plusp unread)
                          (progn (funcall slanted 0 height t)
                                 (prog1 (page-columns measured width height level)
                                   (funcall slanted 0 height nil))))))
        (if (cdr columns)
            (multiple-value-bind (by-column unread-by-column made-by-column) (lines-of columns)
              (if (< unread-by-column unread)
                  (values by-column unread-by-column made-by-column)
                  (values placed unread made)))
            (values placed unread made))))))

(defun line-words-and-glyphs (placed cut-lines measured original unruled slanted width height level slope paper
                              core)
  "The words and characters of the lines PLACED (as PICTURE-LINES gives them,
CUT-LINES those made by cutting) of a scanned picture WIDTH by HEIGHT, its ink
darker than LEVEL, its paper and darkest ink PAPER and CORE: the words found
and measured on MEASURED, the picture made level with its rules taken out; the
characters cut from ORIGINAL and UNRULED (the picture with its straight rules
alone taken out), SLOPE its tilt, the rules at a slant put back for them by
SLANTED (as PICTURE-WORDS makes it). As three values: the words and the
characters, each in the order found, the last first, and how many characters
were cut, none kept once more than *SCAN-CHARACTERS-MOST* are. :TOO-MANY when
more than *SCAN-WORDS-MOST* words and marks standing alone are found."
  (declare (type grey-pixels measured) (type fixnum width height level))
  (let ((words '()) (word-count 0) (glyphs '()) (glyph-count 0))
    (declare (type fixnum word-count glyph-count))
    (loop with letters = (median-of (loop for (nil nil top . bottom) in placed
                                          when (<= 6 (- bottom top) (floor height 8)) collect (- bottom top)))
          for (left right . line) in placed do
      (destructuring-bind (top . bottom) line
        (let ((tall (- bottom top)))
          (when (<= 6 tall (floor height 8))
            (flet ((runs-of (picture)
                     ;; the runs of ink of the band in PICTURE, letters, not a dash or an underline: ink in two
                     ;; fifths of the rows of the line, or of the page's typical line where this one is taller,
                     ;; so that small figures set beside a taller label on its line (an amount at the far end
                     ;; of a total's row) are read too
                     (let ((columns (make-array width :element-type 'fixnum :initial-element 0)))
                       (loop for y from top below bottom
                             do (let ((at (* y width)))
                                  (loop for x from left below right
                                        when (< (aref picture (+ at x)) level) do (incf (aref columns x)))))
                       (remove-if-not (lambda (run)
                                        (>= (loop for y from top below bottom
                                                  count (loop for x from (car run) below (cdr run)
                                                              thereis (< (aref picture (+ (* y width) x)) level)))
                                            (* 0.4 (min tall letters))))
                                      (ink-runs columns 1 (max 2 (floor tall 3)))))))
              ;; the words, found and measured with the rules at a slant taken out
              (let ((here '()))
                (dolist (run (runs-of measured))
                  (let ((word (measure-word measured width level (car run) top (cdr run) bottom paper core)))
                    (when (member line cut-lines :test #'eq) (setf (word-box-cut word) t))
                    (when (< (- (cdr run) (car run)) tall) (setf (word-box-lone word) t))
                    (setf (word-box-column word) left)
                    (when (> (incf word-count) *scan-words-most*)
                      (return-from line-words-and-glyphs :too-many))
                    (push word words)
                    (push word here)))
                ;; the characters, cut with only the straight rules taken out, each in the word it falls in most;
                ;; none once more than *SCAN-CHARACTERS-MOST* are cut, as then none are set beside others
                (when (and here (<= glyph-count *scan-characters-most*))
                  (funcall slanted top bottom t)
                  (dolist (run (runs-of measured))
                    (let ((word (let ((best nil) (most -1))
                                  (dolist (w here best)
                                    (let ((over (- (min (cdr run) (word-box-x1 w)) (max (car run) (word-box-x0 w)))))
                                      (when (> over most) (setf best w most over)))))))
                      (dolist (glyph (word-glyphs original unruled level slope measured width height
                                                  (car run) top (cdr run) bottom))
                        (setf (glyph-word glyph) word)
                        (incf glyph-count)
                        (push glyph glyphs))))
                  (funcall slanted top bottom nil))))))))
    (values words glyphs glyph-count)))

(defun faint-marks (all core level)
  "ALL, the words and marks of a scanned picture whose darkest ink is CORE and
whose ink is darker than LEVEL, parted as two values: those dark enough to be
letters, and those too faint, what is left at the edges of a rule taken out.
Too faint is lighter than halfway from CORE to LEVEL; or, where half of the
marks or more are that light, a page printed in a light ink beside a dark logo
or heading, lighter than halfway from their middle ink, so that it keeps its
words."
  (let ((faint-least (let ((least (/ (+ core level) 2)))
                       (if (and all (>= (* 2 (count-if (lambda (w) (> (word-box-ink w) least)) all)) (length all)))
                           (/ (+ (max core (median-of (mapcar #'word-box-ink all))) level) 2)
                           least))))
    (values (remove-if (lambda (w) (> (word-box-ink w) faint-least)) all)
            (remove-if-not (lambda (w) (> (word-box-ink w) faint-least)) all))))

(defun picture-words (grey width height &optional level skipped counts)
  "The words of the scanned picture GREY, WIDTH by HEIGHT, measured, as a
PICTURE-READING. Lines are found across the page and cut where they
touch (SPLIT-LINES); where that leaves bands unread, they are found in each
column of the page apart (PAGE-COLUMNS) instead when that leaves fewer unread,
as two columns of text set at different leading do. The words are found and
measured on the picture made level (STRAIGHTENED), their rows those of the level
picture: a word's row in GREY is its row plus the tilt times its column. A mark
narrower than its line is tall, standing apart from the words about it (a figure
alone in a table's cell, an initial, a list's number), is LONE: its characters
are among the characters, set beside others for copies as any are, but it is no
word, neither among the words nor set beside its line. Ink is darker than LEVEL,
and the page's paper and darkest ink are read from its rows but those SKIPPED (a
bit for each row), as PAGE-LEVEL gives both unless they are given, with
COUNTS, the pixels of the rows not skipped counted by grey level, so that a
band printed darker does not make the rest of the page's words read as marks too
faint to be letters. NIL when it holds too little or too much ink to be a page
of text, or more than *SCAN-WORDS-MOST* words and marks standing alone, or
marks too faint to be letters, as soon as that many are found."
  (declare (type grey-pixels grey) (type fixnum width height))
  (unless level
    (multiple-value-setq (level skipped counts) (page-level grey width height)))
  (let* ((counts (or counts (grey-histogram grey :width width :skipped skipped)))
         (ink (+ (loop for g below level sum (aref counts g))
                 (if skipped
                     (loop for y below height
                           when (= 1 (sbit skipped y))
                             sum (count-if (lambda (g) (< g level)) grey :start (* y width) :end (* (1+ y) width)))
                     0))))
    (declare (type fixnum level ink))
    (when (or (< ink (* 0.002 (length grey))) (> ink (* 0.4 (length grey))))
      (return-from picture-words nil))
    (let* ((paper (paper-grey counts level))
           (core (core-grey counts level))
           (tilt (page-tilt grey width height level ink))
           (original grey)
           ;; a character is found with only the straight rules about it taken out (a stamp's frame, an
           ;; underline): a rule traced at a slant runs along the letters it touches, and would reshape them
           (unruled (without-rules grey width height level paper :slanted nil))
           (slope (if (< (abs tilt) 0.0003) 0 tilt))
           (level-grey (if (zerop slope) grey (straightened grey width height tilt paper)))
           (rules 0)
           ;; the picture made level with its straight rules taken out, then those at a slant, each pixel's place
           ;; and grey kept to put back (TAKEN)
           (taken (make-array 256 :element-type 'fixnum :adjustable t :fill-pointer 0))
           (measured (multiple-value-bind (cleaned count)
                         (without-rules level-grey width height level paper :slanted nil)
                       (setf rules (+ count (without-slanted-rules level-grey cleaned width height level paper
                                                                   (max 80 (floor height 20)) taken)))
                       cleaned))
           (changed (sort (coerce taken '(simple-array fixnum (*))) #'<))
           ;; the rules at a slant put back into the rows FROM to TO, or taken out again, where characters
           ;; are cut or the page's columns and blank paper read with the straight rules alone taken out
           (slanted (lambda (from to back)
                      (loop for k from (changed-from changed (* from width)) below (length changed)
                            for entry = (aref changed k)
                            for at = (floor entry 256)
                            while (< at (* to width))
                            do (setf (aref measured at) (if back (mod entry 256) paper)))))
           (rows (make-array height :element-type 'fixnum :initial-element 0))
           (words '())
           (glyphs '())
           (glyph-count 0)
           (unread-bands 0)
           (cut-lines '()))
      (declare (type grey-pixels measured))
      (dotimes (y height)
        (job-check-stop)
        (let ((at (* y width)) (n 0))
          (declare (type fixnum at n))
          (dotimes (x width) (when (< (aref measured (+ at x)) level) (incf n)))
          (setf (aref rows y) n)))
      (multiple-value-bind (placed unread made) (picture-lines measured rows width height level slanted)
        (setf unread-bands unread cut-lines made)
        (multiple-value-bind (found found-glyphs found-count)
            (line-words-and-glyphs placed cut-lines measured original unruled slanted width height level slope paper
                                   core)
          (when (eq found :too-many) (return-from picture-words nil))
          (setf words found glyphs found-glyphs glyph-count found-count)))
      (funcall slanted 0 height t)
      (let* ((parted (multiple-value-list (faint-marks (nreverse words) core level)))
             (marks (first parted))
             (words (remove-if #'word-box-lone marks))
             (faint (faint-glyphs (second parted) original unruled measured slope width height paper level core)))
        (setf glyphs (if (> glyph-count *scan-characters-most*)
                         '()
                         (split-joined (nreverse glyphs) level (floor (+ core level) 2))))
        (when (> (length glyphs) *scan-characters-most*)
          (setf glyphs '()))
        (setf glyphs (let ((kept (make-hash-table :test 'eq)))
                       (dolist (word marks) (setf (gethash word kept) t))
                       (remove-if-not (lambda (g) (gethash (glyph-word g) kept)) glyphs))
              ;; the characters of marks too faint to be letters, where no character was read
              faint (and glyphs faint
                         (glyphs-outside (sort faint #'> :key (lambda (g) (* (glyph-box-width g)
                                                                             (glyph-box-height g))))
                                         glyphs :apart t)))
        (when (> (+ (length glyphs) (length faint)) *scan-characters-most*)
          (setf faint '()))
        (multiple-value-bind (paper-noise paper-grain) (blank-paper-noise measured width height rows level)
          (make-picture-reading :words words :tilt tilt
                                :glyphs (nconc glyphs faint)
                                :paper paper-noise :paper-grain paper-grain
                                :ruled (ruled-grid-p original width height rows)
                                :rules rules
                                :ink (reduce #'+ rows)
                                :tall-bands unread-bands))))))

(declaim (inline blank-row-p))
(defun blank-row-p (rows y)
  "True when no ink lies in row Y nor within 3 rows of it, ROWS counting each
row's pixels of ink."
  (declare (type (simple-array fixnum (*)) rows) (type fixnum y))
  (loop for k from (- y 3) to (+ y 3) always (zerop (aref rows k))))

(defun blank-paper-noise (grey width height rows level)
  "How far the blank paper of GREY (WIDTH by HEIGHT) strays from its
mean, the root of its mean squared difference from it. The paper is that
of the rows holding no ink, nor any row within 3 of them (ROWS counts
each row's ink, darker than LEVEL), between the lines and in the margins
above and below them, where no ink's blur reaches. As a second value, how
far that paper strays pixel by pixel: the middle, over every other pixel of
every other such row, of the least of how far each lies from the mean of
its two neighbours across, down and on either slant. A scanner's grain
moves each pixel on its own; a line or a grid a program drew runs the same
along its length, so this stays at 0 on such a page however much the first
value grows. Both are NIL when no such row is left."
  (declare (type grey-pixels grey) (type fixnum width height level) (type (simple-array fixnum (*)) rows))
  (let ((n 0) (sum 0) (squares 0) (sampled 0)
        (counts (make-array 512 :element-type 'fixnum :initial-element 0)))
    (declare (type fixnum n sum sampled) (type integer squares))
    (loop for y from 3 below (- height 3)
          do (when (blank-row-p rows y)
               (let ((at (* y width)))
                 (dotimes (x width)
                   (let ((g (aref grey (+ at x))))
                     (when (>= g level)
                       (incf n) (incf sum g) (incf squares (* g g))
                       (when (and (evenp y) (evenp x) (< 0 x (1- width)))
                         (flet ((off (step)
                                  ;; twice how far the pixel lies from the mean of its two neighbours STEP either side
                                  (abs (- (* 2 g) (aref grey (+ at x step)) (aref grey (- (+ at x) step))))))
                           (incf sampled)
                           (incf (aref counts (min (off 1) (off width) (off (1+ width)) (off (1- width)))))))))))))
    (values (and (plusp n) (float (sqrt (max 0 (- (/ squares n) (expt (/ sum n) 2))))))
            (and (plusp sampled) (/ (counted-fine-middle counts) 2)))))

(defparameter *ruled-grid-least* 4
  "How far apart, at least, in grey levels, the mean greys of a page's blank
paper lie, taken by where they fall within every 8 or 16 pixels across and
down, for the page to be drawn on a grid (RULED-GRID-P).")

(defun ruled-grid-p (grey width height rows)
  "True when the blank paper of GREY (WIDTH by HEIGHT), the rows ROWS counts
no ink in nor within 3 of, holds lines drawn every 8 or 16 pixels both
across and down, as a page drawn on a grid does: the mean greys of its
columns, and of its rows, taken by where they fall within every 8 or 16
pixels, lie *RULED-GRID-LEAST* grey levels apart or more. On such a page
two prints of a character drawn alike are the same pixel for pixel where
they fall alike on the grid, and differ elsewhere as prints do."
  (declare (type grey-pixels grey) (type fixnum width height) (type (simple-array fixnum (*)) rows))
  (let ((columns (make-array width :element-type 'fixnum :initial-element 0))
        (lines (make-array height :element-type 'fixnum :initial-element 0))
        (blank (make-array height :element-type 'bit :initial-element 0))
        (taken 0))
    (declare (type fixnum taken))
    (loop for y from 3 below (- height 3)
          when (blank-row-p rows y)
            do (setf (sbit blank y) 1)
               (incf taken)
               (let ((at (* y width)))
                 (dotimes (x width)
                   (let ((g (aref grey (+ at x)))) (incf (aref columns x) g) (incf (aref lines y) g)))))
    (flet ((apart-p (count total weight)
             ;; the means of the COUNT places, each TOTAL over WEIGHT pixels, gathered by place within 8 or 16
             (loop for period in '(8 16)
                   thereis (let ((totals (make-array period :initial-element 0))
                                 (weights (make-array period :initial-element 0)))
                             (dotimes (k count)
                               (incf (aref totals (mod k period)) (funcall total k))
                               (incf (aref weights (mod k period)) (funcall weight k)))
                             (and (notany #'zerop weights)
                                  (let ((means (map 'list #'/ totals weights)))
                                    (>= (- (reduce #'max means) (reduce #'min means)) *ruled-grid-least*)))))))
      (and (>= taken 16)
           (apart-p width (lambda (x) (aref columns x)) (constantly taken))
           (apart-p height (lambda (y) (aref lines y)) (lambda (y) (* width (sbit blank y))))))))

(defun word-baseline (grey width x0 y0 x1 y1 paper ink)
  "Where the letters in GREY (WIDTH wide) from X0 Y0 below X1 Y1 stand, in
rows from the top, to a fraction of a row. Each row's ink is counted as how
far each pixel is from the picture's PAPER grey to its INK's, a half-tone at
the edge of a stroke in part. The baseline is where that falls below two
fifths of the fullest row's, between the last row above it and the first
below. So the tails of g, p and y below do not count. NIL for no ink."
  (declare (type grey-pixels grey) (type fixnum width x0 y0 x1 y1 paper ink))
  (let ((rows (make-array (- y1 y0) :element-type 'double-float :initial-element 0d0))
        (span (float (max 1 (- paper ink)) 0d0))
        (paper (float paper 0d0)))
    (loop for y from y0 below y1
          do (let ((sum 0d0))
               (declare (type double-float sum))
               (loop for x from x0 below x1
                     do (incf sum (min 1d0 (max 0d0 (/ (- paper (aref grey (+ (* y width) x))) span)))))
               (setf (aref rows (- y y0)) sum)))
    (let* ((fullest (reduce #'max rows)) (least (* 0.4d0 fullest)))
      (when (plusp fullest)
        (loop for k from (1- (length rows)) downto 0
              when (>= (aref rows k) least)
                return (let* ((here (aref rows k))
                              (below (if (< (1+ k) (length rows)) (aref rows (1+ k)) 0d0))
                              ;; between this row's middle and the next's, where the ink falls past LEAST
                              (part (if (> here below) (/ (- here least) (- here below)) 0.5d0)))
                         (+ y0 k 0.5d0 (min 1d0 (max 0d0 part)))))))))

(defun word-slope (grey width level x0 y0 x1 y1 baseline)
  "How far the letters in GREY (WIDTH wide) from X0 Y0 below X1 Y1,
standing on BASELINE, fall for each pixel across. It is the line best
through the foot of each column of ink that stands on the baseline. A
column counts if it is within 3 pixels of the baseline, so that a word
turned a little keeps its ends and the tails of g, p and y below do not
count. NIL for a word less than five times as wide as tall, or with too
few such columns to tell, across too little of it."
  (declare (type grey-pixels grey) (type fixnum width level x0 y0 x1 y1))
  (when (and baseline (>= (- x1 x0) (* 5 (- y1 y0))))
    (let ((points '()) (last-row (min (1- y1) (+ (floor baseline) 3))))
      (loop for x from x0 below x1
            do (loop for y from last-row downto y0
                     when (< (aref grey (+ (* y width) x)) level)
                       do (when (<= (abs (- (+ y 1) baseline)) 3) (push (cons x (+ y 1)) points))
                          (return)))
      (when (and (>= (length points) (* 0.3 (- x1 x0)))
                 (>= (- (reduce #'max points :key #'car) (reduce #'min points :key #'car)) (* 0.6 (- x1 x0))))
        (let* ((n (length points))
               (mx (/ (reduce #'+ points :key #'car) n)) (my (/ (reduce #'+ points :key #'cdr) n))
               (sxx (reduce #'+ points :key (lambda (p) (expt (- (car p) mx) 2))))
               (sxy (reduce #'+ points :key (lambda (p) (* (- (car p) mx) (- (cdr p) my))))))
          (and (plusp sxx) (float (/ sxy sxx))))))))

(defun wide-enough-p (word)
  "True when WORD is three times as wide as its line is tall, so that its
baseline is told well enough to set beside its line's: a word of a letter
or two (a slash, a dot) is not."
  (>= (- (word-box-x1 word) (word-box-x0 word)) (* 3 (- (word-box-y1 word) (word-box-y0 word)))))

(defun measure-word (grey width level x0 y0 x1 y1 paper-grey ink-grey)
  "The WORD-BOX of the pixels of GREY (WIDTH wide) from X0 Y0 below X1 Y1, ink
being darker than LEVEL, its baseline found between the picture's PAPER-GREY and
INK-GREY (WORD-BASELINE). Its ink is the mean of its darkest quarter (the core
of its strokes, alike in thin and bold type). Its paper is only what is clearly
paper (lighter than three quarters of the way from ink to paper)."
  (declare (type grey-pixels grey) (type fixnum width level x0 y0 x1 y1))
  (let ((counts (make-array 256 :element-type 'fixnum :initial-element 0))
        (ink 0) (light 0) (light-sum 0))
    (declare (type fixnum ink light light-sum))
    (loop for y from y0 below y1
          do (loop for x from x0 below x1
                   for g = (aref grey (+ (* y width) x))
                   do (incf (aref counts g))
                      (if (< g level)
                          (incf ink)
                          (progn (incf light) (incf light-sum g)))))
    (let* ((core (let ((wanted (max 1 (ceiling ink 4))) (taken 0) (sum 0))
                   (dotimes (g level (if (plusp taken) (/ sum taken) level))
                     (let ((n (min (aref counts g) (- wanted taken))))
                       (incf taken n) (incf sum (* n g))
                       (when (>= taken wanted) (return (/ sum taken)))))))
           (rough-paper (if (plusp light) (/ light-sum light) 255))
           (low (+ level (* 0.25 (- rough-paper level))))
           (high (- rough-paper (* 0.25 (- rough-paper level))))
           (half 0) (paper 0) (paper-sum 0) (paper-squares 0))
      (declare (type fixnum half paper paper-sum) (type integer paper-squares))
      (dotimes (g 256)
        (let ((n (aref counts g)))
          (cond ((< low g high) (incf half n))
                ((>= g high) (incf paper n) (incf paper-sum (* n g)) (incf paper-squares (* n g g))))))
      (let ((baseline (word-baseline grey width x0 y0 x1 y1 paper-grey ink-grey)))
        (make-word-box :x0 x0 :y0 y0 :x1 x1 :y1 y1
                       :baseline (or baseline y1)
                       :slope (word-slope grey width level x0 y0 x1 y1 baseline)
                       :ink (float core) :edges (if (plusp ink) (float (/ half ink)) 0.0)
                       :paper (if (plusp paper) (float (/ paper-sum paper)) 255.0)
                       :noise (if (plusp paper)
                                  (float (sqrt (max 0 (- (/ paper-squares paper) (expt (/ paper-sum paper) 2)))))
                                  0.0))))))
