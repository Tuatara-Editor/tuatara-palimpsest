;;;; scan-findings.lisp --- What is said of copies and of the scanned pages, and their checks.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The copies copies.lisp finds are told in findings, each kind with the rule it
;;;; was found by; so are the pages not judged and why, the pictures not read, and
;;;; marks and words without grain of their own.

(in-package #:palimpsest)

(defparameter *rendered-paper-most* 0.05
  "How far, in grey levels, the blank paper of a page that is one picture may
stray for the page to have been drawn by a program (RENDERED-PAGE-P): all
of it one grey. A born-digital page drawn as a picture gave 0.0; a scanner's
or camera's paper strays by a grey level or more (an honest letter 1.42), and
the same letter with its contrast raised until paper and ink clipped, 0.085.")

(defparameter *rendered-half-tones-least* 1/20
  "The share of the pixels round the characters of a page that is one picture
that must be greys between black and white for it to have been drawn by a
program from text (RENDERED-PAGE-P): a program smooths the edges of the text
it draws (a born-digital page drawn at 150 dots an inch gave 0.22), while a
scanner set to black and white, or a fax, leaves none.")

(defun rendered-page-p (scan)
  "True when SCAN, a SCAN-PICTURE read with its characters, covers its whole
page (85 % of it or more) and was drawn by a program from a page whose text
it would have kept as text, as when a PDF is opened in a picture editor and
saved again. Its blank paper strays by less than *RENDERED-PAPER-MOST*, and
of the pixels round its characters *RENDERED-HALF-TONES-LEAST* or more are
half-tones, as a program smooths text's edges. A scanner's or camera's
grain, and a scanner set to black and white, which leaves no half-tones,
are told apart so; a scan whose paper was whitened and clipped all over is
not, which the finding says."
  (let* ((page (scan-picture-page scan)) (m (scan-picture-mark scan)) (glyphs (scan-picture-glyphs scan))
         (media (page-media page))
         (page-area (* (- (third media) (first media)) (- (fourth media) (second media)))))
    (when (and glyphs (scan-picture-paper scan) (< (scan-picture-paper scan) *rendered-paper-most*)
               (plusp page-area) (>= (mark-area m) (* 0.85 page-area)))
      (let ((half-tones 0) (pixels 0))
        (dolist (g glyphs)
          (loop for p across (glyph-pixels g)
                do (incf pixels) (when (< 15 p 240) (incf half-tones))))
        (and (plusp pixels) (>= (/ half-tones pixels) *rendered-half-tones-least*))))))

(defun rendered-page-findings (pdf revision scans)
  "The findings, worth a look, of SCANS that are a whole page drawn by a
program from text (RENDERED-PAGE-P), one for all such pages."
  (let ((rendered (remove-if-not #'scan-picture-rendered scans)))
    (when rendered
      (let ((pages (sort (remove-duplicates (mapcar (lambda (s) (1+ (page-index (scan-picture-page s)))) rendered))
                         #'<)))
        (list (found :look (format nil "~:[~@(~a~) ~:[is one picture~;are one picture each~]~;The picture is a ~
                                        page~*~*~], drawn by a program, not scanned: the whole page is one ~
                                        picture; text a program would have kept as text. A page opened in a ~
                                        picture editor and saved again is so, and so is one an app or printer ~
                                        driver printed as a picture, a screenshot, or a scan whose paper was ~
                                        whitened until all of it is one grey."
                                     *picture-file* (pages-words pages) (rest pages))
                     :rule (format nil "A page a program makes keeps its text as text; a scanned page is one picture ~
                                        with a scanner's grain in its paper. One picture with none, its blank paper ~
                                        straying by less than ~a of a grey level, the edges of its text smoothed into ~
                                        half-tones (~d % or more of the pixels round them, which a scanner set to ~
                                        black and white leaves none of), was drawn by a program from a page that held ~
                                        its text as text, or its paper whitened all over."
                                   *rendered-paper-most* (round (* 100 *rendered-half-tones-least*)))
                     :revision (revision-index revision) :page (first pages) :tally (list nil nil pages)
                     :objects (remove-duplicates (mapcar (lambda (s) (mark-object (scan-picture-mark s))) rendered))
                     :details (loop for s in rendered
                                    collect (format nil "page ~d: ~a, ~:d by ~:d pixels, blank paper straying ~,2f"
                                                    (1+ (page-index (scan-picture-page s)))
                                                    (scan-named (scan-picture-mark s))
                                                    (scan-picture-width s) (scan-picture-height s)
                                                    (scan-picture-paper s)))
                     :evidence (pictures-evidence pdf revision
                                                  (loop for s in rendered repeat 10
                                                        append (ends-objects (scan-picture-mark s))))
                     :method :page-made-picture :kind :page-made-picture))))))

(defparameter *copy-why-words*
  '((:grid . "a whole number of blocks of 8 by 8 pixels apart on the grid of the JPEG the page is kept as, ~
             or was saved as once")
    (:stamp . "in an ink or at an angle unlike the page's text")
    (:light . "far lighter than the page's text, none of them a character of the page made lighter")
    (:jpeg . "on a page kept as a JPEG, which keeps clean prints alike")
    (:smooth . "their cores straying less than their page's, as smoothed prints do")
    (:faint . "their page's prints too alike to tell grain from compression or level steps")
    (:flat . "sharing most of their ink grey for grey with the prints about them, as black and white smoothed does")
    (:stepped . "their page's grey levels stepped alike for every print, as a JPEG kept without loss since or a ~
                 picture of few grey levels steps them")
    (:resaved . "one of them what a JPEG save with the page's own steps makes of the other laid over it")
    (:uneven . "on a page whose prints of one character are too unlike each other to judge it as a whole")
    (:regreyed . "one of them the other with its greys changed by one rule, darker or lighter")
    (:rewritten . "strokes alone, one of them where a later save changed the page's picture, the other where it ~
                   did not")
    (:doubled . "on a page whose columns or rows repeat, as one made larger by the nearest pixel has them")
    (:near . "on a page where prints that are not the same come nearer than a scanner's grain leaves them")
    (:many . "on a page that repeats its prints pixel for pixel all over"))
  "Why a group of copies is named as it is (the sixth of a group COPIED-GLYPHS
gives), in words.")

(defun fraction-words (fraction)
  "FRACTION in words, as a rule says how near or far: \"half\", \"a third\",
\"a quarter\", else its value to two places and \"times\"."
  (cond ((= fraction 1/2) "half") ((= fraction 1/3) "a third") ((= fraction 1/4) "a quarter")
        (t (format nil "~,2f times" fraction))))

(defparameter *copy-reports*
  (list
   (list :strong :copied
         (lambda (c) (not (or (eq (copy-group-strength c) :look) (copy-group-laid c))))
         "~:d characters of the scanned page~p are copies of one another, the grain of their ink too: copied within ~
          the scan, or typed onto it."
         "No scanner draws a character twice alike: each print of it differs in the grain of its ink and in where the ~
          blur falls on the pixels. Two characters that share a block of pixels the same, grey level for grey level, ~
          the ink of the block straying as a print's does, or whose ink is the same in every pixel on a page kept ~
          without loss, are one character copied, or both drawn by a program, as typed text is. Characters only alike, ~
          however near, are not named so: clean prints can come near each other. Letters the blur joined to a ~
          neighbour are cut apart at the neck between them and set beside the rest as pieces. How alike characters ~
          typically are is measured on each scanned page apart, and two characters are set beside each other by the ~
          less of their pages'.")
   (list :strong :copied
         (lambda (c) (and (eq (copy-group-strength c) :strong) (copy-group-laid c)))
         "~:d characters of the scanned page~p are copies of one another, the grain of their ink too: copied within ~
          the scan, or a stamp, a logo or a signature laid on the pages by software."
         "No scanner draws a character twice alike: two characters that share a block of pixels the same, grey level ~
          for grey level, the ink of the block straying as a print's does, are one copied. These are taller than the ~
          type of their pages, or stand at the same place on most pages: a stamp, a logo or a signature kept as a ~
          picture and laid on each page by a program does so, as offices do honestly, as well as a mark copied to ~
          deceive. Whether such a mark belongs there is for the examiner to judge.")
   (list :look :same
         (lambda (c) (eq (copy-group-why c) :stamp))
         "~:d characters of the scanned page~p are the same pixel for pixel, in an ink or at an angle unlike the ~
          page's text: a stamp drawn by software, or characters copied there."
         "No scanner draws a character twice alike, but a program draws its characters the same every time: a stamp an ~
          office's software lays on a scan, a date or a received mark, repeats its figures pixel for pixel. These ~
          characters are in an ink unlike the page's text (red, blue or green on black type, or a grey far from the ~
          type's), or turned 10 degrees or more against the page's lines, as a stamp is, and none of them is the same ~
          as a character outside them; and the stamp is as a program draws it: the grey levels of its characters' ~
          cores (their pixels no lighter than halfway from the darkest to the lightest of each box) typically stray ~
          from their middle by less than 0.6 of what the page's characters' cores do, or the paper within their boxes ~
          by less than a fifth of what the paper within the page's characters' boxes does, as a stamp drawn and laid ~
          on a scan does and a stamp pressed on paper and scanned with the page, carrying its grain, does not; it ~
          repeats two shapes or more; and every character of a shape repeated in it is the same as the others of that ~
          shape, or nearer to them than prints are. A figure copied over another in a pressed stamp, or over every ~
          print of its shape, stays a strong sign. Characters typed onto a scan in the page's own ink and at its angle ~
          are a strong sign; whether such a stamp belongs there is for the examiner to judge.")
   (list :look :same
         (lambda (c) (and (eq (copy-group-strength c) :look) (member (copy-group-why c) '(:faint :stepped :flat))))
         "~:d characters of the scanned page~p are the same pixel for pixel on a page whose prints a JPEG kept without ~
          loss, few grey levels, black and white smoothed or faint grain can make the same: copied within the scan, ~
          or prints made the same so."
         (lambda ()
           (format nil "No scanner draws a character twice alike, but the steps a JPEG saved and kept without loss ~
                        since, or a picture of few grey levels, lays on a page's grey levels are the same for every ~
                        print of a character, and where its prints also differ by less than ~d grey levels they lay ~
                        them alike: two honest prints can come out the same pixel for pixel, the grain and all. So ~
                        does a page, or a part of one, made black and white without dithering and then smoothed, ~
                        wherever two prints' black and white fell alike: their characters share most of their ink grey ~
                        for grey with the prints about them. A copy laid pixel for pixel on such a page is named here, ~
                        with which of these holds, worth a look, never missed; a strong sign it is not."
                       *judged-alike-least*)))
   (list :look :same
         (lambda (c) (and (eq (copy-group-strength c) :look) (member (copy-group-why c) '(:doubled :near :many))))
         "~:d characters of the scanned page~p are the same pixel for pixel on a page whose making lays prints ~
          alike: prints made the same so, or copied within the scan."
         (lambda ()
           (format nil "No scanner draws a character twice alike: its grain keeps even the nearest two prints of a ~
                        page apart. A page made larger or smaller, a black and white page written again in greys, or a ~
                        page drawn by a program and saved with loss has no grain between its prints. What strays in ~
                        their ink is the making's, a JPEG's ringing or a filter's edge, the same wherever two prints ~
                        fell alike on the pixels they were made from, and such a page holds prints the same pixel for ~
                        pixel with nothing copied. Three signs of it are read from the page and its own characters. ~
                        Its columns or rows repeat, one in ~r or more the same as the one before from end to end, as a ~
                        page made larger by the nearest pixel has them. Or two of its prints that are not the same lie ~
                        nearer than a quarter of how alike its prints of one shape typically are, where a scanner's ~
                        grain would keep them apart, and such pairs and the groups the same pixel for pixel number ~r ~
                        or more together; pairs a whole number of blocks apart on a JPEG's grid, which the grid ~
                        explains, do not count, and one such pair beside one group the same is a copy saved again ~
                        beside a copy. Or its groups the same pixel for pixel lie at more than ~r moves, one character ~
                        in ~r or more among them. A move is how far apart the two of a pair lie: the letters of a word ~
                        or a line laid again share one move and count once, so a forger's copy of a line is no such ~
                        sign. Characters the same pixel for pixel on such a page are named here, worth a look, never ~
                        missed; a strong sign they are not, since a copy laid there cannot be told from the page's own ~
                        prints."
                       (round 1 *doubled-share-least*) *alike-signs-least* *alike-groups-least*
                       (round 1 *alike-groups-share*))))
   (list :look :same
         (lambda (c) (eq (copy-group-why c) :light))
         "~:d characters of the scanned page~p are the same pixel for pixel, far lighter than the page's text: a ~
          stamp or a print in a light ink, or characters copied there and made lighter."
         "Characters far lighter than the page's text, too faint to be read as letters at its level, are read at a ~
          level of their own and set beside the rest. A program draws a stamp or a form's print in a light ink the ~
          same every time, so the same pixels there are worth a look; they are a strong sign where one of them is a ~
          character of the page with its greys changed by one rule, as a copy made lighter is.")
   (list :look :copied
         (lambda (c) (eq (copy-group-why c) :resaved))
         "~:d characters of the scanned page~p are what a JPEG save with the page's own steps makes of other ~
          characters of it laid over them: copied within the scan, then saved again as a JPEG."
         (lambda ()
           (format nil "A JPEG rounds the frequencies of each block of 8 by 8 pixels to its steps. Saved again with ~
                        the same steps, a JPEG's blocks come out as they were, and a character copied from elsewhere ~
                        on the page comes out as that save makes the copy: nearer to it than any print a scanner draws ~
                        comes to another. Each character is set beside the nearest print of its shape; that print, ~
                        moved by up to a pixel to lie best over it, two pixels of paper round it, is saved with the ~
                        page's own steps and decoded again. The character is named when it lies ~a as far or less from ~
                        that as from the print as it lies, the two ~d grey levels apart or more. On the honest pages ~
                        measured the nearest prints came to 0.63 of the way at the least, characters so copied to 0.18 ~
                        to 0.37. Two marks a program laid alike on a page kept as a JPEG, as a logo or a stamp, may ~
                        come as near; whether such marks belong there is for the examiner to judge."
                       (fraction-words *resaved-copy-most*) *resaved-copy-least*)))
   (list :look :copied
         (lambda (c) (eq (copy-group-why c) :uneven))
         "~:d characters of the scanned page~p are far nearer one another than its prints of one character are, on ~
          a page whose prints are too unlike each other to judge it as a whole: copied within the scan, or alike by ~
          chance."
         (lambda ()
           (format nil "On a photograph, as a phone takes, light, focus and sharpening change from print to print, and ~
                        prints of one character lie too far apart for the page to be judged as a scan is: fewer than ~
                        ~d of them have a print of their shape within ~d grey levels. A character copied from ~
                        elsewhere on the page keeps its source's pixels, and stays far nearer its source than such ~
                        prints come to each other. So the page's characters are set beside the page's own all the ~
                        same, against how alike its prints are within ~d grey levels, or the prints on their own lines ~
                        where those are more alike, as where part of a page comes from a calmer source: two are named ~
                        when each is the other's nearest, their ink alike to a quarter of that, and three times as ~
                        near as to the next of its shape. The other letters of a word copied with them are not counted ~
                        among the prints of their lines; a line of too few prints of its own to tell, beside the pair, ~
                        names none, and a stroke alone is judged by the prints of its own line only. A character is ~
                        also set beside the prints of the judged pages, not the other way, and named when alike to one ~
                        to a quarter of that page's likeness, as a letter brought from a clean page is. Likeness alone ~
                        is worth a look, never a strong sign, and so are two characters the same pixel for pixel ~
                        there. Marks less than half as tall as their page's type (specks, dots, dashes), pairs set ~
                        beside each other over less than a quarter of a typical character's ink once ink the scanner ~
                        clipped is set aside, two marks of one grey without grain (bold type or a monospace column ~
                        clipped flat), and pieces of rules are left out, and a stroke alone is named only when the ~
                        paper about it is as alike as its ink. The page's words are not measured for grain."
                       *alike-sampled-least* *alike-within* *uneven-within*)))
   (list :look :copied
         (lambda (c) (eq (copy-group-why c) :regreyed))
         "~:d characters of the scanned page~p are other characters of it with their greys changed by one rule, ~
          made darker or lighter: copied within the scan and given another ink."
         (lambda ()
           (format nil "Two prints of a character in one ink differ in their grain and in where the blur falls; one ~
                        print in another ink differs in its shape too. A character copied from elsewhere on the page ~
                        and recoloured keeps its source's shape and grain with every grey changed by one rule, a ~
                        darker grey always the darker. Each character of a judged page is set beside the two of its ~
                        size whose greys follow its own most closely, the ink of one laid along a straight line ~
                        through the greys of the other, moved by up to a pixel and a half; the root of the mean ~
                        squared difference left is set beside how near the page's characters typically come to their ~
                        nearest so. Two are named when they lie ~a as far apart as that or nearer, within half of how ~
                        alike the page's prints of one shape are, and one is ~a as dark again as the other or more. ~
                        On the honest pages measured pairs came as near as 0.14 of the typical, but each of nearly the ~
                        other's darkness (0.89 to 1.07), a character copied and made blue to 0.24, 2.34 times as dark. ~
                        Strokes alone, pieces of rules and marks wider than a letter are left out; a mark without ~
                        grain of its own, as a copy filled with a flat ink is, is set beside the others but not ~
                        measured. Two prints in two inks of one stamp or one plate may come as near; whether such ~
                        marks belong there is for the examiner to judge."
                       (fraction-words *regreyed-copy-near*) (fraction-words (- *regreyed-copy-slope* 1)))))
   (list :look :copied
         (lambda (c) (near-copy-p c))
         "~:d characters of the scanned page~p are nearer one another than prints of one character are: copied within ~
          the scan and saved again, or alike by chance, as clean prints on pages kept as JPEG or JPEG 2000, or ~
          smoothed, can be."
         "A copy saved again as a JPEG or a JPEG 2000 with loss is no longer alike pixel for pixel, but stays nearer ~
          its source than prints of a character are to one another: two characters whose ink is alike to half of how ~
          alike the scan's characters of the same shape typically are, or each the other's nearest and twice as near ~
          as to the next of its shape. Two prints of a character now and then come as near, on a clean page nearer ~
          still, so likeness alone is worth a look, never a strong sign; pieces cut from letters the blur joined, set ~
          beside others by their likeness, are worth a look at most, as two prints of the same letters cut at the same ~
          neck come nearer each other than prints of a letter do; and so are characters the same pixel for pixel over ~
          less than two characters' width where they fall alike on a JPEG's grid of 8 by 8 pixels, which keeps clean ~
          prints alike block for block, and wider ones there on a page whose prints repeat so at many places, as a ~
          page drawn by a program and saved as a JPEG does. On a page kept as a JPEG, or smoothed by the scanner's ~
          software, clean prints of one character come alike, and two characters alike there by their likeness ~
          alone are worth a look, never a strong sign. A character of too little shape, a stroke alone (l, I, a ~
          plain 1 or 7, a dash), comes near another stroke by chance, and is named by its likeness only when the two ~
          pixels of paper about it are as alike as its ink, the two each the other's nearest, as a stroke copied ~
          with the paper round it stays; a mark taller by half than the type, five times as tall as it is wide, ~
          taller by a tenth than the type and three times as tall as it is wide, or three times as wide as it is ~
          tall and wider by half than a character, is a piece of a rule and no character; a hyphen, a minus sign or ~
          a dash is a character, a stroke alone."))
  "The findings of characters copied, in order: each (STRENGTH KIND TEST WORDS
RULE). KIND, :same for characters the same pixel for pixel that a program can
draw so (CHECK-BARE-MARKS), :copied for the rest (CHECK-COPIED-CHARACTERS).
TEST, a function of a group COPIED-GLYPHS gives, picks the groups of the
finding; WORDS, a format control of the count of characters and of pages; RULE,
a format control of nothing, or a function of nothing giving the rule with the
figures of the parameters it states.")

(defun near-copy-p (group)
  "True when GROUP, a group of copies as COPIED-GLYPHS gives it, is named
only for being nearer than prints of one character are: worth a look, and
named for no other reason (*COPY-WHY-WORDS*)."
  (not (or (eq (copy-group-strength group) :strong)
           (member (copy-group-why group)
                   '(:stamp :faint :stepped :flat :light :resaved :uneven :regreyed :doubled :near :many)))))

(defparameter *near-pairs-page-most* 5
  "The most groups of characters near one another (NEAR-COPY-P) a page may
name for them to stay worth a look (NEAR-COPIES-NOTED). On honest pages
that name more, clean prints come alike as a whole; the fullest forged page
whose finding rested on near characters alone named 3.")

(defun near-copies-noted (copies &optional (place (constantly nil)))
  "COPIES, the groups of copies of a file as COPIED-GLYPHS gives them, as two
values: those that stay as they are, and those near one another only
\(NEAR-COPY-P) that are noted for the record instead, each (GROUP .
REASON). REASON is :PIECE for a group holding a piece cut at a neck or a
mark wider than a letter (GLYPH-SPLIT), :PROSE for one whose characters
PLACE, a function of a character, all gives :PROSE (PLACE-WORTH-CHANGING),
and :MANY for the rest on a page that names more than
*NEAR-PAIRS-PAGE-MOST* such groups. A group further apart than half of how
alike its page's prints are, named only as each other's nearest, stays."
  (let ((kept '()) (noted '()) (pages (make-hash-table :test 'equal)))
    (dolist (c copies)
      (let ((group (copy-group-glyphs c)))
        (cond ((not (near-copy-p c)) (push c kept))
              ((some #'glyph-split group) (push (cons c :piece) noted))
              ((every (lambda (g) (eq (funcall place g) :prose)) group) (push (cons c :prose) noted))
              (t (push c (gethash (glyph-page (first group)) pages))
                 (push c kept)))))
    (let ((many (loop for groups being the hash-values of pages
                      when (> (length groups) *near-pairs-page-most*) append groups)))
      (values (remove-if (lambda (c) (member c many :test #'eq)) (nreverse kept))
              (append (nreverse noted) (mapcar (lambda (c) (cons c :many)) many))))))

(defparameter *near-noted-words*
  '((:piece . "a piece cut at a neck, or a mark wider than a letter, among them")
    (:prose . "in running text or boilerplate, where a change would serve no one")
    (:many . "on a page naming more than ~r such groups, whose prints come alike"))
  "Why a group of characters near one another is noted, not named
\(NEAR-COPIES-NOTED), by its reason, in words, a FORMAT control of
*NEAR-PAIRS-PAGE-MOST*.")

(defun near-noted-finding (pdf revision scans noted)
  "The finding, for the record, of the groups of characters NOTED, each
\(GROUP . REASON) as NEAR-COPIES-NOTED gives them, of SCANS; NIL for none."
  (when noted
    (let ((pages (sort (remove-duplicates (loop for ((group)) in noted append (mapcar #'glyph-page group))) #'<))
          (pictures (glyphs-objects scans (loop for ((group)) in noted append group))))
      (found :record
             (format nil "~:d characters of the scanned page~p come near one another as clean prints of one ~
                          character can: pieces of wider marks, characters in running text or boilerplate, where a ~
                          change would serve no one, or pages whose prints come alike as a whole; for the record."
                     (loop for ((group)) in noted sum (length group)) (length pages))
             :rule (format nil "Characters nearer one another than prints of one character are, as a copy saved ~
                                again stays, are worth a look; but two pieces cut from letters the blur joined, and ~
                                the groups of a page that names more than ~r, were common on honest scans, and no ~
                                forged pair at the place of a forgery was one of them; and a pair in running text or ~
                                boilerplate lies where a change would serve no forger. They are noted here, each with ~
                                its place, for the examiner to look at." *near-pairs-page-most*)
             :revision (revision-index revision) :page (1+ (first pages)) :objects pictures
             :details (loop for ((group difference block alike nil why) . reason) in noted
                            collect (format nil "~a; ~a" (copy-group-words scans group difference block alike why)
                                            (format nil (cdr (assoc reason *near-noted-words*))
                                                    *near-pairs-page-most*)))
             :evidence (pictures-evidence pdf revision pictures)
             :kind (and (find :prose noted :key #'cdr) :near-pairs)
             :place (and (find :prose noted :key #'cdr) :prose)))))

(defun copy-group-words (scans group difference block alike why)
  "A group of copies, GROUP of SCANS, in words: where each is, how alike they
are (DIFFERENCE grey levels, or the same pixel for pixel over BLOCK, (WIDTH
HEIGHT INK)), WHY they are named as they are, and how alike the scan's
characters of the same shape are (ALIKE)."
  (format nil "~{~a~^, ~}: ~:[~:[alike to ~,1f grey levels~;the same grey in every pixel of their ink~*, their ~
               paper apart~]~*~;~2*the same pixel for pixel over ~{~d by ~d pixels, ~:d of them ink~}~]~@[, ~a~], the ~
               scan's characters of the same shape alike to ~,1f"
          (mapcar (lambda (g) (glyph-words scans g)) group)
          block (zerop difference) difference block
          (let ((words (cdr (assoc why *copy-why-words*)))) (and words (format nil words)))
          alike))

(defun copy-findings (pdf revision scans copies not-judged kind)
  "The findings of the groups of characters COPIES of SCANS copied among
them (COPIED-GLYPHS), one for each report of *COPY-REPORTS* that has any,
each saying how many characters NOT-JUDGED were not judged; for KIND
:COPIED, the groups near one another only that NEAR-COPIES-NOTED notes are
one finding for the record after them."
  (let ((place (glyph-place-reader pdf revision scans)))
    (multiple-value-bind (copies noted) (if (eq kind :copied) (near-copies-noted copies place) (values copies '()))
      (append (report-copies pdf revision scans copies not-judged kind place)
              (let ((note (near-noted-finding pdf revision scans noted))) (and note (list note)))))))

(defun glyph-place-reader (pdf revision scans)
  "A function of a character of SCANS giving what its place is to a forger
\(PLACE-WORTH-CHANGING), from the line of its page's text it lies on; the
lines of each page read once."
  (let ((pages (make-hash-table :test 'equal)))
    (lambda (glyph)
      (let ((scan (scan-of-glyph scans glyph)))
        (when scan
          (let* ((page (scan-picture-page scan))
                 (lines (multiple-value-bind (lines seen) (gethash (page-index page) pages)
                          (if seen lines (setf (gethash (page-index page) pages)
                                               (page-text-lines pdf revision page))))))
            (and lines
                 (place-worth-changing
                  (line-at-box lines (picture-page-box (scan-picture-mark scan) glyph (scan-picture-width scan)
                                                       (scan-picture-height scan)))))))))))

(defun report-copies (pdf revision scans copies not-judged kind place)
  "The findings of COPY-FINDINGS, one for each report of *COPY-REPORTS* of
KIND that has groups among COPIES; a report of groups near one another
only (NEAR-COPY-P) is of the kind :NEAR-PAIRS, on a place worth changing
when PLACE gives :FIELD for one of its characters."
  (loop for (strength report-kind test words rule) in *copy-reports*
        for these = (and (eq report-kind kind) (remove-if-not test copies))
        when these
          collect (let ((pages (sort (remove-duplicates (loop for (group) in these append (mapcar #'glyph-page group)))
                                     #'<))
                        (pictures (glyphs-objects scans (loop for (group) in these append group))))
                    (found strength
                           (format nil words (loop for (group) in these sum (length group)) (length pages))
                           :rule (if (functionp rule) (funcall rule) (format nil rule))
                           :revision (revision-index revision) :page (1+ (first pages)) :objects pictures
                           :tally (list (loop for (group) in these sum (length group)) "character"
                                        (mapcar #'1+ pages))
                           :details (append (loop for (group difference block alike nil why) in these
                                                  collect (copy-group-words scans group difference block alike why))
                                            (and not-judged (list (not-judged-words not-judged))))
                           :evidence (pictures-evidence pdf revision pictures)
                           :kind (and (every #'near-copy-p these) :near-pairs)
                           :place (and (every #'near-copy-p these)
                                       (some (lambda (c)
                                               (some (lambda (g) (eq (funcall place g) :field)) (copy-group-glyphs c)))
                                             these)
                                       :field)
                           :method (if (eq strength :strong) :characters-composed :characters-composed-resaved)))))

(defun unjudged-reasons (scan alike sampled near measured)
  "Every reason a scanned picture, SCAN (or NIL), was not judged: :unread
alone when no words were read from it, :black-and-white alone when it is
black and white (BLACK-AND-WHITE-P), else those of :drawn, :faint (its
characters ALIKE to less than *JUDGED-ALIKE-LEAST*), :uneven (of SAMPLED characters
set beside others only NEAR had one of their shape within 30 grey levels),
:ruled, :joined (its lines run together, MEASURED characters read), or :few
when none holds and too few were sampled."
  (cond ((and scan (scan-picture-unread scan)) (list :unread))
        ((and scan (black-and-white-p scan)) (list :black-and-white))
        (t (let ((reasons (remove nil (list (and scan (scan-picture-drawn scan) :drawn)
                                            (and alike (not (judged-alike-p alike)) :faint)
                                            (and sampled (>= sampled *alike-sampled-least*)
                                                 (< near *alike-sampled-least*) :uneven)
                                            (and scan (plusp (scan-picture-rules scan))
                                                 (>= (* 10 (scan-picture-rules scan)) (scan-picture-ink scan)) :ruled)
                                            ;; lines run together only where they leave enough unread to tell
                                            (and scan (plusp (scan-picture-tall-bands scan))
                                                 (or (null measured) (null (scan-picture-characters scan))
                                                     (< measured (* *scan-read-least* (scan-picture-characters scan))))
                                                 :joined)))))
             (if (or reasons (and sampled (>= sampled *alike-sampled-least*))) reasons (list :few))))))

(defun scan-picture-key (scan)
  "How SCAN, a SCAN-PICTURE, is named among the pictures measured: (OBJECT .
PAGE), its picture's object number and its page's index from 0."
  (cons (mark-object (scan-picture-mark scan)) (page-index (scan-picture-page scan))))

(defun unjudged-pages (scans pictures)
  "The scanned pages of SCANS not judged, each (PAGE REASONS ALIKE SAMPLED
NEAR MIDDLE SCAN UNEVEN), PAGE counting from 1: those PICTURES (how alike
characters are on each, UNEVEN as PICTURE-LIKENESS gives it) measured and
found too faint or drawn, and those of no character to measure."
  (flet ((scan-of (key) (find key scans :key #'scan-picture-key :test #'equal)))
    (append (loop for ((object . page) alike measured sampled near middle nil uneven)
                    in (remove-duplicates pictures :key #'first :test #'equal :from-end t)
                  for scan = (scan-of (cons object page))
                  unless (and (judged-alike-p alike) (not (and scan (scan-picture-drawn scan))))
                    collect (list (1+ page) (unjudged-reasons scan alike sampled near measured)
                                  alike sampled near middle scan uneven))
            (loop for scan in scans
                  ;; a picture kept twice is checked where it was read first
                  unless (or (find (scan-picture-key scan) pictures :key #'first :test #'equal)
                             (and (scan-picture-twin scan) (not (scan-picture-unread scan))))
                    collect (list (1+ (page-index (scan-picture-page scan))) (unjudged-reasons scan nil nil nil nil)
                                  nil nil nil nil scan nil)))))

(defun unjudged-reason-words (reason plural)
  "Why copies and grain were not checked on a page, or on more than one
when PLURAL, for REASON (UNJUDGED-REASONS), in words."
  (ecase reason
    (:unread (if plural "no words could be read from their pictures" "no words could be read from its picture"))
    (:black-and-white (if plural
                          "they are black and white, where honest prints of one character come out the same pixel ~
                           for pixel as copies do, and hold no grain"
                          "it is black and white, where honest prints of one character come out the same pixel for ~
                           pixel as copies do, and holds no grain"))
    (:joined (if plural
                 "their lines run together, too close to be told apart"
                 "its lines run together, too close to be told apart"))
    (:few "too few characters to tell how alike prints of one are")
    (:ruled "characters could not be found among the rules")
    (:uneven "prints of one character are too unlike each other to measure, as where light, focus or sharpening ~
              change across a photograph")
    (:faint "the scan's grain is too faint to tell prints apart")
    (:drawn (if plural
                "their paper and ink as flat as a program draws them, or as an app's clipping leaves them"
                "its paper and ink as flat as a program draws them, or as an app's clipping leaves them"))))

(defun unjudged-detail (reason page alike sampled near middle scan uneven)
  "What was measured on PAGE, not judged for REASON, in words: ALIKE, how
alike its characters are, SAMPLED and NEAR as UNJUDGED-REASONS takes them,
MIDDLE, how alike those near are, UNEVEN how alike its prints are within
*UNEVEN-WITHIN* when its copies were sought all the same; NIL when nothing
measured is said for REASON."
  (case reason
    (:faint (format nil "page ~d: characters of the same shape alike to ~,1f grey levels; ~d are needed~:[~;; ~
                         characters the same pixel for pixel, grain and all, sought all the same~]"
                    page alike *judged-alike-least* (>= alike *exact-grain-least*)))
    (:uneven (format nil "page ~d: of ~:d characters set beside others, ~:d had one of their shape within ~d grey ~
                          levels~@[, alike to ~,1f~]; ~d are needed~@[; within ~d grey levels they are alike to ~,1f, ~
                          and characters far nearer one another than that sought all the same~]"
                     page sampled near *alike-within* middle *alike-sampled-least* (and uneven *uneven-within*)
                     uneven))
    (:drawn (if (eq (scan-picture-drawn scan) :flat)
                (format nil "page ~d: its blank paper strays by ~,1f grey levels and its characters' cores by a grey ~
                             level or less~@[; characters of the same shape alike to ~,1f~]"
                        page (scan-picture-paper scan) alike)
                (format nil "page ~d: its blank paper is ruled on a grid and strays pixel by pixel by ~,2f grey ~
                             levels, as a program draws it~@[; characters of the same shape alike to ~,1f~]"
                        page (scan-picture-paper-grain scan) alike)))
    ((:few :ruled :joined)
     (and sampled (< sampled *alike-sampled-least*)
          (format nil "page ~d: ~:d character~:p set beside others; ~d are needed" page sampled
                  *alike-sampled-least*)))))

(defun unjudged-findings (revision scans pictures)
  "The findings, for the record, of the scanned pages of SCANS not judged
\(UNJUDGED-PAGES), one for each reason with the pages it holds for, each
detail said once, under the first reason it belongs to."
  (let ((unjudged (unjudged-pages scans pictures)) (told '()))
    (loop for reason in '(:unread :black-and-white :joined :few :ruled :uneven :faint :drawn)
          ;; each picture's, for a page may hold several
          for these = (stable-sort (remove-if-not (lambda (u) (member reason (second u))) unjudged) #'< :key #'first)
          for pages = (remove-duplicates (mapcar #'first these))
          when these
            collect (found :record (format nil "Copies and grain not checked on ~a: ~a."
                                           (pages-words pages) (format nil (unjudged-reason-words reason (rest pages))))
                           :rule (format nil "Copies are told by the grain of the scan, which no two prints of a ~
                                              character share. Where characters of the same shape differ by less ~
                                              than ~d grey levels on a scanned page (a picture drawn rather than ~
                                              scanned, made black and white, or smoothed) every print looks like a ~
                                              copy, and none is told on it; nor where there are too few characters ~
                                              to tell how alike prints are, as on a page whose characters touch the ~
                                              rules of a table so that they cannot be cut apart from them, or whose ~
                                              lines are set so close that they run together; nor where fewer than ~
                                              ~d characters have a print of their shape within ~d grey levels, as ~
                                              on a photograph whose light, focus or sharpening change across the ~
                                              page; nor on a picture whose blank paper strays by less than half a ~
                                              grey level and whose characters' cores by a grey level or less, as a ~
                                              program draws a page or an app's clipping leaves one. Every reason ~
                                              that holds for a page is given, but for a page of which no words could ~
                                              be read, which is said alone, and what was measured is said once, ~
                                              under the first reason it belongs to; lines run together are named ~
                                              only where fewer than half the characters the page's ink holds were ~
                                              read. Each page is measured apart, so that a page of a file put ~
                                              together from two sources is not judged by the other's grain. Nothing ~
                                              is judged on such a page: neither copies nor characters without grain ~
                                              of their own; but where its characters of the same shape differ by a ~
                                              grey level or more, characters the same pixel for pixel, the grain of ~
                                              their ink too, are still sought and named, as no two prints share ~
                                              their grain. On a photograph whose prints are too unlike, characters ~
                                              far nearer one another than its prints are within ~d grey levels are ~
                                              still sought, and named worth a look at most."
                                         *judged-alike-least* *alike-sampled-least* *alike-within* *uneven-within*)
                           :revision (revision-index revision) :page (first (first these))
                           :objects (remove-duplicates (mapcar (lambda (s) (mark-object (scan-picture-mark s))) scans))
                           :details (loop for (page nil alike sampled near middle scan uneven) in these
                                          for said = (unjudged-detail reason page alike sampled near middle scan
                                                                      uneven)
                                          when (and said
                                                    (not (member said details :test #'string=))
                                                    (not (member said told :test #'string=)))
                                            collect said into details
                                          finally (setf told (append details told)) (return details))))))

(defun partly-read-findings (revision scans pictures)
  "The findings, for the record, of the judged scanned pages of SCANS on
which only some of the characters were read: a band of lines run together
left unread, or fewer than *SCAN-READ-LEAST* of those its ink holds."
  (loop for ((object . page) alike measured) in (remove-duplicates pictures :key #'first :test #'equal :from-end t)
        for scan = (find (cons object page) scans :key #'scan-picture-key :test #'equal)
        for about = (and scan (scan-picture-characters scan))
        for bands = (if scan (scan-picture-tall-bands scan) 0)
        when (and (judged-alike-p alike) about (or (plusp bands) (< measured (* *scan-read-least* about))))
          collect (found :record (if (plusp bands)
                                     (format nil "Copies and grain checked on ~:d of about ~:d characters on page ~d: ~
                                                  ~:d band~:p of lines run together ~:[was~;were~] left unread, the ~
                                                  rest of the page read."
                                             measured about (1+ page) bands (> bands 1))
                                     (format nil "Copies and grain checked on ~:d of about ~:d characters on page ~d: ~
                                                  the rest could not be cut from the rules, from one another or from ~
                                                  lines run together."
                                             measured about (1+ page)))
                         :rule (format nil "Characters are cut apart where a column holds no ink, and rules are taken ~
                                            out first. Characters set against the rules of a table on both sides, or ~
                                            run together, cannot always be cut apart; nor can lines set so close that ~
                                            their small letters run into one another, or crossed by a mark such as a ~
                                            signature, which are left unread where they meet, the rest of the page ~
                                            read. Such characters are not set beside others, and a copy among them ~
                                            goes unseen. How many characters a page holds is reckoned from its ink ~
                                            once the rules are taken out, over its characters' middle ink; the ~
                                            reckoning strays, so a page is named when fewer than half are read, and ~
                                            whenever lines run together were left unread.")
                         :revision (revision-index revision) :page (1+ page)
                         :objects (list (mark-object (scan-picture-mark scan))))))

(defun near-twin-findings (revision scans)
  "The findings of the scanned pictures of SCANS that show the page of one
read before them again, their pixels a little changed (NEAR-TWIN): for the
record when every character and mark of it lies as the first picture's does,
worth a look when some do not, where the two differ named."
  (loop for scan in scans
        for near = (scan-picture-near scan)
        for twin = (scan-picture-twin scan)
        when near
          collect (destructuring-bind (count differs marks) near
                    (let ((page (1+ (page-index (scan-picture-page scan))))
                          (first (1+ (page-index (scan-picture-page twin))))
                          (boxes (append differs
                                         (mapcar (lambda (m) (list (ink-mark-x0 m) (ink-mark-y0 m)
                                                                   (ink-mark-x1 m) (ink-mark-y1 m)))
                                                 marks))))
                      (found (if boxes :look :record)
                             (if boxes
                                 (format nil "The scanned page ~d shows page ~d again, its pixels a little changed, ~
                                              but for ~{~a~^ and ~}, which differ from page ~d's at their place, ~
                                              from ~d,~d to ~d,~d in its pixels."
                                         page first
                                         (append (and differs (list (format nil "~:d of its ~:d characters"
                                                                            (length differs) count)))
                                                 (and marks (list (format nil "~:d mark~:p as large as a signature ~
                                                                               or a stamp"
                                                                          (length marks)))))
                                         first
                                         (reduce #'min boxes :key #'first) (reduce #'min boxes :key #'second)
                                         (reduce #'max boxes :key #'third) (reduce #'max boxes :key #'fourth))
                                 (format nil "The scanned page ~d shows page ~d again, its pixels a little changed: ~
                                              its characters were checked for copies and grain on page ~d."
                                         page first first))
                             :rule (concatenate 'string "A page kept twice, decoded by another program or saved "
                                                        "again, keeps its characters and marks where they were "
                                                        "and nearly the same, pixel for pixel; two scans of a page "
                                                        "do not. Its characters are checked once, on the first, as "
                                                        "they would all be copies of one another else, and of its "
                                                        "marks only those unlike the first's are set beside the "
                                                        "others. Characters or marks that differ from the first's "
                                                        "at their place were changed on one of the two.")
                             :revision (revision-index revision) :page page
                             :objects (remove nil (list (mark-object (scan-picture-mark scan))
                                                        (mark-object (scan-picture-mark twin)))))))))

(defun left-out-finding (revision scans left)
  "The finding, for the record, of the LEFT strips of SCANS' characters not
set beside others; NIL when there are none."
  (when (plusp left)
    (found :record (format nil "~:d strip~:p of the scanned pages' characters not set beside others: exact copies ~
                                among them may be missed." left)
           :rule (format nil "Exact copies are told by strips of characters the same pixel for pixel. A file of more ~
                              characters than can be counted so, or a character more than 1,000 pixels across, has ~
                              strips that are not set beside others; copies among them can still be told by their ~
                              likeness.")
           :revision (revision-index revision) :page (1+ (page-index (scan-picture-page (first scans))))
           :objects (remove-duplicates (mapcar (lambda (s) (mark-object (scan-picture-mark s))) scans)))))

(defun not-judged-finding (revision scans not-judged)
  "The finding, for the record, of the characters NOT-JUDGED of SCANS, too
few pixels left once clipped ink is set aside; NIL when there are none."
  (when not-judged
    (let ((pages (sort (remove-duplicates (mapcar #'glyph-page not-judged)) #'<)))
      (found :record (format nil "~a, on ~a." (not-judged-words not-judged) (pages-words (mapcar #'1+ pages)))
             :rule (format nil "Ink a scanner clipped to one grey is the same in every print, and would make any two ~
                                prints alike: it is set aside when characters are set beside each other, and a ~
                                character with too few pixels left beside every other is not judged, neither a copy ~
                                nor a print.")
             :revision (revision-index revision) :page (1+ (first pages))
             :objects (glyphs-objects scans not-judged)
             :details (capped-lines (loop for g in not-judged repeat 50 collect (glyph-words scans g)) 50
                                     (length not-judged))))))

(defun not-read-findings (pdf revision not-read)
  "The findings, for the record, of the scanned pictures NOT-READ, each
\(PAGE MARK WHY) as SCAN-PICTURES gives them: one for each reason."
  (loop for why in (remove-duplicates (mapcar #'third not-read) :test #'equal)
        collect (let* ((these (remove why not-read :key #'third :test-not #'equal))
                       (pages (sort (remove-duplicates (mapcar (lambda (u) (1+ (page-index (first u)))) these)) #'<)))
                  (found :record (format nil "The scanned picture~:[~;s~] on ~a ~:[was~;were~] not read (~:[~;of ~
                                              each, ~]~a): no copies, grain, words unlike the rest or JPEG blocks ~
                                              were looked for there."
                                         (rest these) (pages-words pages) (rest these) (rest these) why)
                         :rule (format nil "The pixels of a scanned page are read to look for characters copied within ~
                                            it, words unlike the rest and pieces saved apart. A picture kept in a form ~
                                            not read here, larger than *palimpsest-scan-pixels* allows, or that the ~
                                            sandbox could not turn into pixels (a JPEG, a JPEG 2000, a fax or a JBIG2 ~
                                            picture), is named rather than passed over in silence: nothing is claimed ~
                                            of it either way.")
                         :revision (revision-index revision) :page (first pages)
                         :objects (remove-duplicates (mapcar (lambda (u) (mark-object (second u))) these))
                         :details (loop for (page mark) in these
                                        collect (if (mark-strips mark)
                                                    (format nil "page ~d: ~a" (1+ (page-index page)) (scan-named mark))
                                                    (format nil "page ~d: the picture~:[ ~a (object ~d)~;~]"
                                                            (1+ (page-index page)) *picture-file* (mark-text mark)
                                                            (mark-object mark))))
                         :evidence (pictures-evidence pdf revision (loop for (nil mark) in these
                                                                         repeat 10
                                                                         append (ends-objects mark)))))))

(defun jbig2-symbol-finding (pdf revision)
  "The finding, for the record, of the scanned pages of REVISION kept as JBIG2
with symbol dictionaries (JBIG2-SYMBOL-CODED-P), one for them all; NIL for
none. Only the segment headers are read, never the picture; an encrypted
file's are not read, as its streams are not decrypted."
  (unless (or *picture-file* (pdf-encrypted pdf))
    (let ((found '()))
      (loop for (mark page) in (scan-marks pdf revision)
            do (dolist (number (mark-objects mark))
                 (let* ((object (and (picture-jbig2-p pdf revision number) (revision-object pdf revision number)))
                        (dict (and object (pdf-indirect-get object :value))))
                   (when (and dict (jbig2-symbol-coded-p pdf revision dict (stream-data pdf object)))
                     (pushnew (list (1+ (page-index page)) number) found :test #'equal)))))
      (when found
        (let ((pages (sort (remove-duplicates (mapcar #'first found)) #'<))
              (objects (sort (remove-duplicates (mapcar #'second found)) #'<)))
          (found :record (format nil "The scanned picture~:[~;s~] on ~a ~:[is~;are~] kept as JBIG2 with symbol ~
                                      dictionaries: characters of one shape are printed from one stored print by the ~
                                      coder's design, and any character may have been swapped for one that looks ~
                                      like it as the page was scanned. Neither characters alike nor the digits read ~
                                      there can be trusted."
                                 (rest objects) (pages-words pages) (rest objects))
                 :rule (format nil "A JBIG2 coder that keeps symbol dictionaries matches each character of a page ~
                                    against the prints it has stored and prints the one it takes it for in its ~
                                    place: identical characters are what it makes, and a lossy match can put a 6 ~
                                    for an 8, as Xerox WorkCentre copiers were shown to do in 2013. Read from the ~
                                    picture's segment headers alone: a text region that refers to a symbol ~
                                    dictionary. A page of generic regions only is coded pixel by pixel and is not ~
                                    named.")
                 :revision (revision-index revision) :page (first pages) :objects objects
                 :details (loop for (page number) in (reverse found)
                                collect (format nil "page ~d: the picture (object ~d)" page number))
                 :evidence (pictures-evidence pdf revision (subseq objects 0 (min 10 (length objects))))))))))

(defun black-and-white-run-findings (revision scans runs)
  "The findings, worth a look, of RUNS, characters copied within black and
white pages (BLACK-AND-WHITE-RUNS), one for each run."
  (loop for (scan (across down) pairs) in runs
        for mark = (scan-picture-mark scan)
        for page = (1+ (page-index (scan-picture-page scan)))
        collect (found :look
                       (format nil "On page ~d, ~:[~a has~;the picture has~*~] ~d characters the same pixel for ~
                                    pixel as ~d others ~d pixels across and ~d down from them: a word or a figure ~
                                    copied within the black and white page, or printed twice alike."
                               page *picture-file* (scan-named mark) (length pairs) (length pairs) across down)
                       :rule (format nil "On a black and white page a print is one bit a pixel, and honest prints of a ~
                                          character often come out the same pixel for pixel, so a character alone the ~
                                          same as another tells nothing. ~d or more such characters moved by one ~
                                          offset from one line of the page, near each other, are a run copied; on ~
                                          the honest pages kept as fax (CCITT) no more than two lay so. A picture kept ~
                                          as JBIG2 is not searched, as its coder may print every character of one ~
                                          shape from one print."
                                     *black-and-white-run-least*)
                       :revision (revision-index revision) :page page
                       :objects (glyphs-objects scans (loop for (a b) in pairs collect a collect b))
                       :details (loop for (a b) in pairs
                                      collect (format nil "~a, the same as ~a"
                                                      (glyph-words scans b) (glyph-words scans a)))
                       :method :characters-composed)))

(defun bare-mark-finding (pdf revision scans marks)
  "The finding, worth a look, of the groups MARKS of SCANS' marks without
grain of their own the same pixel for pixel; NIL when there are none."
  (when marks
    (let ((pages (sort (remove-duplicates (loop for group in marks append (mapcar #'glyph-page group))) #'<))
          (pictures (glyphs-objects scans (loop for group in marks append group))))
      (found :look (format nil "~:d marks on ~a are the same pixel for pixel, with no grain of their own: drawn by a ~
                                program, or prints the scanner clipped."
                           (loop for group in marks sum (length group)) (pages-words (mapcar #'1+ pages)))
             :rule (format nil "A scanner sets each pixel of a print in part by chance, by the grain of the paper and ~
                                where the blur falls, and so prints no character twice alike. A mark whose ink strays ~
                                by a grey level or less (or a fifth of what the page's characters typically stray) ~
                                has no grain of its own: two of them the same pixel for pixel were drawn by a ~
                                program, or are prints that the scanner clipped to one grey alike.")
             :revision (revision-index revision) :page (1+ (first pages)) :objects pictures
             :tally (list (loop for group in marks sum (length group)) "mark" (mapcar #'1+ pages))
             :details (loop for group in marks
                            collect (format nil "~{~a~^, ~}: the same pixel for pixel, with no grain of their own, ~
                                                 the scan's characters of the same shape alike to ~,1f"
                                            (mapcar (lambda (g) (glyph-words scans g)) group)
                                            (reduce #'min group :key #'glyph-alike)))
             :evidence (pictures-evidence pdf revision pictures)
             :method :typed-into-scan :kind :no-grain))))

(defun bare-entry-words (scans kind words members)
  "A word or line without grain of its own, in words: KIND :word or :line,
its WORDS, and MEMBERS, its characters, found among SCANS."
  (let* ((scan (scan-of-glyph scans (first members))) (m (scan-picture-mark scan))
         (first-word (first words)) (last-word (car (last words))))
    (destructuring-bind (x0 y0 x1 y1)
        (picture-page-box m first-word (scan-picture-width scan) (scan-picture-height scan) (scan-picture-tilt scan))
      (declare (ignore x1 y1))
      (format nil "~:[a word~;a line of ~:*~d words~] at x ~d, y ~d (~a): ~:d characters, none with grain of its own"
              (and (eq kind :line) (length words)) (round x0) (round y0)
              (pixels-words m (word-box-x0 first-word) (scan-row scan (word-box-x0 first-word) (word-box-y0 first-word))
                            (word-box-x1 last-word) (scan-row scan (word-box-x1 last-word) (word-box-y1 last-word)))
              (length members)))))

(defun bare-word-findings (pdf revision scans bare)
  "The findings, worth a look, of the words and lines BARE of SCANS without
grain of their own, each (KIND WORDS MEMBERS): one for each page, from the
first."
  (let ((by-page (make-hash-table)))
    (dolist (entry bare) (push entry (gethash (glyph-page (first (third entry))) by-page)))
    (loop for page in (sort (loop for p being the hash-keys of by-page collect p) #'<)
          collect (let* ((entries (sort (gethash page by-page) #'< :key (lambda (e) (word-box-y0 (first (second e))))))
                         (lines (count :line entries :key #'first)) (words (count :word entries :key #'first))
                         (pictures (glyphs-objects scans (loop for e in entries append (third e)))))
                    (found :look (format nil "On page ~d, ~@[~a~]~:[~; and ~]~@[~a~] of the scanned page ~
                                              ~:[has~;have~] no grain of ~:[its~;their~] own: drawn into the scan by a ~
                                              program, or in bold or heavier type, or ink, a stamp or coloured ink the ~
                                              scanner clipped."
                                         (1+ page)
                                         (and (plusp lines) (if (= lines 1) "a line" (format nil "~d lines" lines)))
                                         (and (plusp lines) (plusp words))
                                         (and (plusp words) (if (= words 1) "a word" (format nil "~d words" words)))
                                         (> (+ lines words) 1) (> (+ lines words) 1))
                           :rule (format nil "A scanner sets each pixel of a print in part by chance, by the grain of ~
                                              the paper and where the blur falls, so that the core of every print ~
                                              (its pixels no lighter than halfway from its darkest to its lightest ~
                                              grey) strays by some grey levels, however wide its strokes. A word or a ~
                                              line whose characters' cores stray by a grey level or less, or by a ~
                                              fifth of what the page's characters typically stray, was drawn into the ~
                                              picture by a program, as a picture editor's text tool draws text; or ~
                                              its ink is one grey for another reason: a scanner that clips dark ink, ~
                                              a stamp or a coloured ink to one level, or a type heavier than the page ~
                                              measures it against.")
                           :revision (revision-index revision) :page (1+ page) :objects pictures
                           :details (loop for (kind ws members) in entries
                                          collect (bare-entry-words scans kind ws members))
                           :evidence (pictures-evidence pdf revision pictures)
                           :method :typed-into-scan :kind :no-grain)))))

;;; The checks of the scanned pages, each reading them once (SCANS-READ)

(defun check-scans-read (pdf revision)
  "For the record, what of REVISION's scanned pages could not be examined:
pages not judged for copies and grain (UNJUDGED-FINDINGS), pages read in
part (PARTLY-READ-FINDINGS), pages showing another again, examined on that
one (NEAR-TWIN-FINDINGS, worth a look where the two differ), strips of
characters not set beside others (LEFT-OUT-FINDING), characters not judged
\(NOT-JUDGED-FINDING) and pictures whose pixels could not be read
\(NOT-READ-FINDINGS), so that no page goes unexamined unsaid."
  (let* ((reading (scans-read pdf revision)) (scans (scan-reading-scans reading))
         (pictures (scan-reading-pictures reading)))
    (remove nil (append (unjudged-findings revision scans pictures)
                        (partly-read-findings revision scans pictures)
                        (near-twin-findings revision scans)
                        (list (left-out-finding revision scans (scan-reading-left reading))
                              (not-judged-finding revision scans (scan-reading-not-judged reading)))
                        (not-read-findings pdf revision (scan-reading-not-read reading))))))

(defun check-rendered-pages (pdf revision)
  "The scanned pages of REVISION that are a whole page drawn by a program
from text (RENDERED-PAGE-FINDINGS)."
  (rendered-page-findings pdf revision (scan-reading-scans (scans-read pdf revision))))

(defun check-unlike-words (pdf revision)
  "The words of REVISION's scanned pages whose ink, edges or paper stand
apart from the words beside them, or that sit off their line's baseline or
are turned against it (SCAN-WORD-FINDINGS), worth a look at most."
  (loop for scan in (scan-reading-scans (scans-read pdf revision)) append (scan-word-findings pdf revision scan)))

(defun check-copied-characters (pdf revision)
  "The characters of REVISION's scanned pages that are copies of one another,
on one page or across them (COPY-FINDINGS), and the runs copied within black
and white pages (BLACK-AND-WHITE-RUN-FINDINGS)."
  (let* ((reading (scans-read pdf revision)) (scans (scan-reading-scans reading)))
    (append (copy-findings pdf revision scans (scan-reading-copies reading) (scan-reading-not-judged reading)
                           :copied)
            (black-and-white-run-findings revision scans (scan-reading-runs reading)))))

(defun check-bare-marks (pdf revision)
  "Worth a look, the characters of REVISION's scanned pages the same pixel
for pixel that a program can draw so: a stamp, a light ink, or prints a
page kept without loss makes alike (COPY-FINDINGS of kind :same); and the
marks without grain of their own the same pixel for pixel
\(BARE-MARK-FINDING)."
  (let* ((reading (scans-read pdf revision)) (scans (scan-reading-scans reading)))
    (append (copy-findings pdf revision scans (scan-reading-copies reading) (scan-reading-not-judged reading) :same)
            (remove nil (list (bare-mark-finding pdf revision scans (scan-reading-marks reading)))))))

(defun check-typed-text (pdf revision)
  "Worth a look, the words and lines of REVISION's scanned pages without
grain of their own (BARE-WORD-FINDINGS)."
  (let ((reading (scans-read pdf revision)))
    (bare-word-findings pdf revision (scan-reading-scans reading) (scan-reading-bare reading))))

(defun check-text-layer (pdf revision)
  "Each scanned page's invisible text layer set against its pixels
\(LAYER-FINDINGS), worth a look at most."
  (layer-findings pdf revision (scan-reading-scans (scans-read pdf revision))))

(defun check-resolution (pdf revision)
  "For the record, the resolution each scanned page of REVISION was scanned
at, where it can be told (RESOLUTION-FINDINGS)."
  (resolution-findings pdf revision (scan-reading-scans (scans-read pdf revision))))

(defun check-jbig2 (pdf revision)
  "For the record, the scanned pages of REVISION kept as JBIG2 with symbol
dictionaries (JBIG2-SYMBOL-FINDING)."
  (remove nil (list (jbig2-symbol-finding pdf revision))))
