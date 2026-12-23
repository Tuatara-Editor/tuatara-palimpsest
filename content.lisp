;;;; content.lisp --- A PDF's pages and what each draws: text, filled shapes and pictures, with where.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each page of a revision is read from its page tree, what it inherits
;;;; with it, and its content streams are read as the operators they hold:
;;;; the text each shows (its characters by the font's ToUnicode map, else
;;;; its encoding, else the codes themselves in hex), in which font, size,
;;;; colour and render mode, and where on the page; each shape filled and
;;;; each picture placed, with its box. What a page draws in one revision is
;;;; then set beside what it drew in the revision before. Nothing is drawn:
;;;; the operators are only followed, each page and all pages together held
;;;; to a count of them.

(in-package #:palimpsest)

(defparameter *most-operators* 2000000
  "The most operators of one page's content followed: past them the rest of the page is not read.")

(defparameter *most-operators-in-all* 50000000
  "The most operators followed in all the pages of a PDF, every save's pages
together, a page read again counted again: past them the pages left are not
read, and the report says so.")

(defparameter *most-marks-kept* 1000000
  "The most marks of pages read kept to be used again, all pages together:
past them those kept longest are let go, and read again when needed.")

(defparameter *deepest-form* 8
  "How deep form XObjects drawn within form XObjects are followed: a page
drawing one deeper has that said among what could not be read.")

(defparameter *longest-shown-string* 1048576
  "The most octets of one string a page shows that are read: the rest of a
longer one is passed over, and that is said among what could not be read.")

(defparameter *curve-flatness* 0.1
  "How near, in points, the straight pieces a curve of a filled shape's
outline is cut into lie to it: a curve is halved until its control points
lie this near the line between its ends. Each piece joins two points of the
curve, so where it bulges out the pieces lie within it, never beyond.")

(defparameter *outline-most-floats* 200000
  "The most coordinates, x and y each one, the outline of one filled shape
or clip may hold once its curves are cut into straight pieces: a shape
whose outline would hold more is taken as having none, as a shape drawn not
opaque is, so that a few operators cannot make millions of points.")

(defparameter *farthest-coordinate* 1d15
  "The farthest from 0 a place, size or matrix entry worked out from a page's
operators goes: one further is taken as this far, so that numbers a file
writes cannot grow without end as its operators are followed.")

;;; Pages

(defstruct (page (:copier nil))
  "A page of a revision: NUMBER, its object's, and GENERATION, the generation
it is referred to by; INDEX from 0; MEDIA and CROP,
its boxes (x0 y0 x1 y1); ROTATE in degrees; RESOURCES, its resource
dictionary; CONTENTS, the object numbers of its content streams; ANNOTS,
its annotations' values (references or dictionaries); DICT, its dictionary;
ANCESTORS, the object numbers of the page-tree nodes above it, nearest
first, whose /Resources, /MediaBox, /CropBox and /Rotate it inherits."
  number (generation 0) index media crop (rotate 0) resources contents annots dict ancestors)

(setf (documentation 'page-p 'function) "True when OBJECT is a PAGE.")

(defun numbers-of (pdf revision value)
  "The numbers of the array VALUE, as a list, VALUE and each of its items
followed in REVISION of PDF when they are references; NIL when it is no
array, or one of its items is no number."
  (let ((numbers (mapcar (lambda (item) (deref pdf revision item)) (pdf-array-items (deref pdf revision value)))))
    (and (every #'realp numbers) numbers)))

(defun box-of (pdf revision value)
  "VALUE, a rectangle as a PDF writes it, as (x0 y0 x1 y1), lowest first, read
in REVISION of PDF (NUMBERS-OF); NIL when it is none."
  (let ((numbers (numbers-of pdf revision value)))
    (when (= (length numbers) 4)
      (destructuring-bind (a b c d) numbers
        (list (min a c) (min b d) (max a c) (max b d))))))

(defun catalogue (pdf revision)
  "REVISION's document catalogue, the dictionary its trailer's /Root names, or NIL."
  (let ((root (dref pdf revision (revision-trailer revision) "/Root")))
    (and (pdf-dictionary-p root) root)))

(defun resource-entries (pdf revision resources kind)
  "What the dictionary RESOURCES names of KIND (\"/Font\", \"/XObject\") in
REVISION of PDF, each (NAME . VALUE); NIL when it names none."
  (let ((entries (dref pdf revision resources kind)))
    (and (pdf-dictionary-p entries) entries)))

(defun form-font-entries (pdf revision resources)
  "The fonts the forms RESOURCES names, and the forms those name in turn, no
deeper than they are drawn (*DEEPEST-FORM*), name among resources of their own:
each once, (NAME . VALUE). Worked out once for each RESOURCES, as pages may
share them."
  (let ((kept (kept-for-pdf (pdf :form-fonts revision) (make-hash-table :test 'eq))))
    (multiple-value-bind (fonts there) (gethash resources kept)
      (if there
          fonts
          (let ((out '()) (met (make-hash-table)) (forms (make-hash-table)))
            (labels ((walk (resources depth)
                       (loop for (nil . value) in (resource-entries pdf revision resources "/XObject")
                             for number = (pdf-ref-p value)
                             for dict = (and number (not (gethash number forms)) (deref pdf revision value))
                             when (name-p (dref pdf revision dict "/Subtype") "/Form")
                               do (setf (gethash number forms) t)
                                  (let ((own (dref pdf revision dict "/Resources")))
                                    (loop for (name . font) in (resource-entries pdf revision own "/Font")
                                          for key = (or (pdf-ref-p font) font)
                                          unless (gethash key met)
                                            do (setf (gethash key met) t)
                                               (push (cons name font) out))
                                    (when (< depth *deepest-form*) (walk own (1+ depth)))))))
              (walk resources 1))
            (setf (gethash resources kept) (nreverse out)))))))

(defun page-font-entries (pdf revision page &key (forms t))
  "The fonts PAGE of REVISION names among its resources, and those of the
forms it names (FORM-FONT-ENTRIES), each once, (NAME . VALUE); NIL when there
are none. With FORMS NIL, the page's own alone; with :WHEN-NONE, the forms'
only where the page names none itself, as one whose whole content was placed as
a form: a picture placed on a page brings the fonts of the program that made it,
which say nothing of the page's own."
  (let ((own (resource-entries pdf revision (page-resources page) "/Font")))
    (if (or (null forms) (and own (eq forms :when-none)))
        own
        (append own
                (remove-if (lambda (entry) (member (cdr entry) own :key #'cdr :test #'equal))
                           (form-font-entries pdf revision (page-resources page)))))))

(defun pages-of (pdf revision)
  "REVISION's pages, in order (a list of PAGE), read from its page tree once:
each with what it inherits from the nodes above it. A node met twice, or
deeper than 64, is passed over and noted."
  (when (eq (revision-pages revision) :unread)
    (let ((pages '()) (seen (make-hash-table)) (count 0) (full nil))
      (labels ((walk (value inherited depth chain)
                 ;; once the pages are as many as may be read, the rest of the tree is left alone
                 (when (>= count *palimpsest-most-objects*)
                   (setf full t)
                   (note pdf "In revision ~d, its page tree holds more than ~:d pages (*palimpsest-most-objects*): ~
                              the rest were not read"
                         (1+ (revision-index revision)) *palimpsest-most-objects*)
                   (return-from walk))
                 (let* ((number (pdf-ref-p value))
                        (node (deref pdf revision value)))
                   (cond ((not (pdf-dictionary-p node)))
                         ((or (> depth 64) (and number (gethash number seen)))
                          (push (if number
                                    (problem :look "its page tree meets object ~d twice, or goes deeper than 64" number)
                                    (problem :look "its page tree goes deeper than 64"))
                                (revision-problems revision)))
                         (t
                          (when number (setf (gethash number seen) t))
                          (let ((inherited (append (loop for key in '("/Resources" "/MediaBox" "/CropBox" "/Rotate")
                                                         for v = (pdf-get node key)
                                                         when v collect (cons key v))
                                                   inherited))
                                (kids (dref pdf revision node "/Kids")))
                            ;; a node of kids, even of none, is no page
                            (if (and (assoc "/Kids" node :test #'equal) (listp kids)
                                     (not (name-p (dref pdf revision node "/Type") "/Page")))
                                (dolist (kid kids)
                                  (when full
                                    (return))
                                  (walk kid inherited (1+ depth) (if number (cons number chain) chain)))
                                (flet ((inherited-value (key)
                                         (deref pdf revision (cdr (assoc key inherited :test #'string=)))))
                                  (incf count)
                                  (push (make-page :number number
                                                   :generation (if (and number (integerp (third value)))
                                                                   (third value)
                                                                   0)
                                                   :index (1- count)
                                                   :dict node
                                                   :ancestors chain
                                                   :media (or (box-of pdf revision (inherited-value "/MediaBox"))
                                                              (list 0 0 612 792))
                                                   :crop (box-of pdf revision (inherited-value "/CropBox"))
                                                   :rotate (let ((r (inherited-value "/Rotate")))
                                                             (if (integerp r) (mod r 360) 0))
                                                   :resources (let ((r (inherited-value "/Resources")))
                                                                (and (pdf-dictionary-p r) r))
                                                   :contents (let ((c (pdf-get node "/Contents")))
                                                               (remove nil (mapcar #'pdf-ref-p
                                                                                   (if (pdf-ref-p c)
                                                                                       (let ((v (deref pdf revision c)))
                                                                                         ;; a reference to an array of
                                                                                         ;; streams, or to a stream
                                                                                         (if (and (listp v)
                                                                                                  (every #'pdf-ref-p v)
                                                                                                  v)
                                                                                             v
                                                                                             (list c)))
                                                                                       (pdf-array-items c)))))
                                                   :annots (let ((a (dref pdf revision node "/Annots")))
                                                             (and (listp a) (not (pdf-dictionary-p a)) a)))
                                        pages)))))))))
        (let ((root (catalogue pdf revision)))
          (when root (walk (pdf-get root "/Pages") '() 0 '()))))
      (setf (revision-pages revision) (nreverse pages))))
  (revision-pages revision))

(defun page-reach (pdf revision page &key (limit 5000) (until (constantly nil)) (annotations t) seen)
  "The numbers of the objects PAGE draws with in REVISION: its own, its
content streams, resources (fonts, pictures, forms within forms) and, with
ANNOTATIONS, its annotations and what they draw with; never its parent, nor
what an outline, a link or an action leads to. At most LIMIT of them (NIL
for no limit), added to SEEN when it is given. Stops at the first number
UNTIL, a function of a number, is true for. The second value is true when
it stopped so or at LIMIT, so that the page may draw with more."
  (reachable pdf revision
             :from (list (and (page-number page) (list :ref (page-number page) 0))
                         (remove-if (lambda (pair)
                                      (or (string= (car pair) "/Parent")
                                          (and (not annotations) (string= (car pair) "/Annots"))))
                                    (page-dict page))
                         (page-resources page))
             :skip '("/Parent" "/P" "/Dest" "/A" "/Prev" "/Next" "/First" "/Last")
             :stop (lambda (number) (eql number (page-number page)))
             :limit limit :until until :seen seen))

(defun drawn-numbers (pdf revision)
  "The numbers of the objects some page of REVISION draws with, its
annotations left out (PAGE-REACH), and of the page-tree nodes the pages
inherit from, as a hash table: what changes what the pages show when it
changes."
  (let ((seen (make-hash-table)))
    (dolist (page (pages-of pdf revision) seen)
      (page-reach pdf revision page :limit nil :annotations nil :seen seen)
      (dolist (n (page-ancestors page)) (setf (gethash n seen) t)))))

(defun inherited-changed-p (page old touched)
  "True when a page-tree node above PAGE is among TOUCHED, a hash table of
object numbers a save adds or changes, and what PAGE inherits or holds
\(its boxes, its turn, its resources) is not what OLD, the page before
that save, had."
  (and old (some (lambda (n) (gethash n touched)) (page-ancestors page))
       (not (and (equal (page-media page) (page-media old)) (equal (page-crop page) (page-crop old))
                 (eql (page-rotate page) (page-rotate old)) (equal (page-resources page) (page-resources old))))))

;;; What each object is to the document

(defun field-name (pdf revision field)
  "The full name of FIELD, a form field's dictionary, its parents' names before its own, joined by full stops."
  (let ((parts '()))
    (loop for node = field then (dref pdf revision node "/Parent")
          repeat 32
          while (pdf-dictionary-p node)
          do (let ((name (dref pdf revision node "/T"))) (when (stringp name) (push name parts))))
    (format nil "~{~a~^.~}" parts)))

(defun form-fields (pdf revision)
  "The fields of REVISION's form, each (NAME NUMBER DICT): the terminal
fields of its /AcroForm's tree, at most 10,000, none met twice."
  (let ((fields '()) (count 0) (seen (make-hash-table)))
    (labels ((walk (value depth)
               (let ((number (pdf-ref-p value)) (dict (deref pdf revision value)))
                 (when (and (pdf-dictionary-p dict) (< depth 32) (< count 10000)
                            (not (and number (gethash number seen))))
                   (when number (setf (gethash number seen) t))
                   (let ((kids (remove-if-not (lambda (k) (pdf-dictionary-p (deref pdf revision k)))
                                              (pdf-array-items (dref pdf revision dict "/Kids")))))
                     (if (and kids (some (lambda (k) (pdf-get (deref pdf revision k) "/T")) kids))
                         (dolist (kid kids) (walk kid (1+ depth)))
                         (progn (push (list (field-name pdf revision dict) number dict) fields)
                                (incf count))))))))
      (let ((form (dref pdf revision (catalogue pdf revision) "/AcroForm")))
        (dolist (field (pdf-array-items (dref pdf revision form "/Fields"))) (walk field 0))))
    (nreverse fields)))

(defun roles-of (pdf revision)
  "What each object of REVISION is to the document, in words, as a hash table
of number to words: its catalogue, document information, pages, their
content, fonts, pictures and annotations, its form's fields, its metadata."
  (or (revision-roles revision)
      (let ((roles (make-hash-table)))
        (flet ((role (value words)
                 (let ((n (pdf-ref-p value))) (when (and n (not (gethash n roles))) (setf (gethash n roles) words)))))
          (let ((trailer (revision-trailer revision)))
            (role (pdf-get trailer "/Root") "the document catalogue")
            (role (pdf-get trailer "/Info") "the document information")
            (role (pdf-get trailer "/Encrypt") "the encryption dictionary"))
          (let ((root (catalogue pdf revision)))
            (role (pdf-get root "/Metadata") "the XMP metadata")
            (role (pdf-get root "/AcroForm") "the form")
            (role (pdf-get root "/Pages") "the page tree")
            (role (pdf-get root "/Outlines") "the outline")
            (role (pdf-get root "/Names") "the name tree")
            (role (pdf-get root "/OCProperties") "the layers (optional content)"))
          (dolist (page (pages-of pdf revision))
            (let ((p (1+ (page-index page))))
              (when (page-number page) (role (list :ref (page-number page) 0) (format nil "page ~d" p)))
              (dolist (c (page-contents page)) (role (list :ref c 0) (format nil "page ~d's content" p)))
              (let ((resources (page-resources page)))
                (loop for (name . value) in (resource-entries pdf revision resources "/Font")
                      do (let ((font (deref pdf revision value)))
                           (role value (format nil "the font ~a~@[ (~a)~] of page ~d" (subseq name 1)
                                               (name-text (pdf-get font "/BaseFont"))
                                               p))))
                (loop for (name . value) in (resource-entries pdf revision resources "/XObject")
                      do (let ((x (deref pdf revision value)))
                           (role value
                                 (format nil
                                         "the ~:[form~;picture~] ~a of page ~d"
                                         (name-p (pdf-get x "/Subtype") "/Image")
                                         (subseq name 1)
                                         p)))))
              (dolist (a (page-annots page))
                (let ((annot (deref pdf revision a)))
                  (role a (format nil "an annotation~@[ (~a)~] on page ~d"
                                  (name-text (pdf-get annot "/Subtype")) p))))))
          (dolist (field (form-fields pdf revision))
            (destructuring-bind (name number dict) field
              (when number (role (list :ref number 0) (format nil "the form field ~s" name)))
              (role (pdf-get dict "/V") (format nil "the value of form field ~s" name)))))
        (setf (revision-roles revision) roles))))

(defun role-words (pdf revision number)
  "What the object NUMBER is to REVISION's document, in words; its /Type or
/Subtype when nothing else says; NIL when nothing does."
  (or (gethash number (roles-of pdf revision))
      (let* ((object (revision-object pdf revision number))
             (value (and object (pdf-indirect-get object :value)))
             (type (or (pdf-get value "/Type") (pdf-get value "/Subtype"))))
        (cond ((name-p type "/ObjStm") "an object stream")
              ((name-p type "/XRef") "a cross-reference stream")
              ((name-p type "/Sig") "a signature")
              ((name-text type) (format nil "an object of type ~a" (name-text type)))))))

;;; Fonts

(defstruct (font (:copier nil))
  "A font as text is read with it: BASE, its /BaseFont without the subset
tag. SUBSET, that tag (ABCDEF) or NIL. SUBTYPE. EMBEDDED, true when the font
itself is kept in the file. TWO-OCTET, true when each character code takes
two octets. UNICODE, a hash table of code to text (its ToUnicode map), or
NIL. TABLE, a vector of 256 characters (its encoding), or NIL. WIDTHS, a
hash table of code to width in thousandths of the size. DEFAULT-WIDTH. SCALE,
what widths are multiplied by (a Type 3 font's matrix). FILE, the reference
to the font file kept in the PDF (/FontFile, /FontFile2 or /FontFile3), or NIL.
NUMBER, its object's number, NIL for a font written inside its resources.
MISNAMED, its codes whose glyph its encoding names as one figure or letter
while its ToUnicode map copies them as another (MISNAMED-CODES). TEXTS, the
characters of TABLE each as a string, made once when first asked for
\(FONT-CODE-TEXT)."
  base
  subset
  subtype
  embedded
  two-octet
  unicode
  table
  (widths (make-hash-table))
  (default-width 500)
  (scale 1)
  file
  number
  misnamed
  texts)

(setf (documentation 'font-p 'function) "True when OBJECT is a FONT.")

(defparameter *glyph-names*
  (let ((table (make-hash-table :test 'equal)))
    (loop for name in '("space" "exclam" "quotedbl" "numbersign" "dollar" "percent" "ampersand" "quotesingle"
                        "parenleft" "parenright" "asterisk" "plus" "comma" "hyphen" "period" "slash" "zero" "one" "two"
                        "three" "four" "five" "six" "seven" "eight" "nine" "colon" "semicolon" "less" "equal" "greater"
                        "question" "at")
          for code from 32 do (setf (gethash name table) (code-char code)))
    (loop for code from 65 to 90 do (setf (gethash (string (code-char code)) table) (code-char code)
                                          (gethash (string (code-char (+ code 32))) table) (code-char (+ code 32))))
    (loop for (name . code) in '(("bracketleft" . 91) ("backslash" . 92) ("bracketright" . 93) ("asciicircum" . 94)
                                 ("underscore" . 95) ("grave" . 96) ("braceleft" . 123) ("bar" . 124)
                                 ("braceright" . 125) ("asciitilde" . 126) ("quoteleft" . #x2018)
                                 ("quoteright" . #x2019) ("quotedblleft" . #x201C) ("quotedblright" . #x201D)
                                 ("endash" . #x2013) ("emdash" . #x2014) ("bullet" . #x2022) ("ellipsis" . #x2026)
                                 ("Euro" . #x20AC) ("fi" . #xFB01) ("fl" . #xFB02) ("minus" . #x2212)
                                 ("trademark" . #x2122) ("dagger" . #x2020) ("daggerdbl" . #x2021)
                                 ("perthousand" . #x2030) ("quotesinglbase" . #x201A) ("quotedblbase" . #x201E)
                                 ("guilsinglleft" . #x2039) ("guilsinglright" . #x203A) ("OE" . #x152) ("oe" . #x153)
                                 ("Scaron" . #x160) ("scaron" . #x161) ("Zcaron" . #x17D) ("zcaron" . #x17E)
                                 ("Ydieresis" . #x178) ("florin" . #x192) ("circumflex" . #x2C6) ("tilde" . #x2DC)
                                 ("dotlessi" . #x131))
          do (setf (gethash name table) (code-char code)))
    (loop for name in '("nbspace" "exclamdown" "cent" "sterling" "currency" "yen" "brokenbar" "section" "dieresis"
                        "copyright" "ordfeminine" "guillemotleft" "logicalnot" "sfthyphen" "registered" "macron"
                        "degree" "plusminus" "twosuperior" "threesuperior" "acute" "mu" "paragraph" "periodcentered"
                        "cedilla" "onesuperior" "ordmasculine" "guillemotright" "onequarter" "onehalf" "threequarters"
                        "questiondown" "Agrave" "Aacute" "Acircumflex" "Atilde" "Adieresis" "Aring" "AE" "Ccedilla"
                        "Egrave" "Eacute" "Ecircumflex" "Edieresis" "Igrave" "Iacute" "Icircumflex" "Idieresis" "Eth"
                        "Ntilde" "Ograve" "Oacute" "Ocircumflex" "Otilde" "Odieresis" "multiply" "Oslash" "Ugrave"
                        "Uacute" "Ucircumflex" "Udieresis" "Yacute" "Thorn" "germandbls" "agrave" "aacute"
                        "acircumflex" "atilde" "adieresis" "aring" "ae" "ccedilla" "egrave" "eacute" "ecircumflex"
                        "edieresis" "igrave" "iacute" "icircumflex" "idieresis" "eth" "ntilde" "ograve" "oacute"
                        "ocircumflex" "otilde" "odieresis" "divide" "oslash" "ugrave" "uacute" "ucircumflex"
                        "udieresis" "yacute" "thorn" "ydieresis")
          for code from 160 do (setf (gethash name table) (code-char code)))
    table)
  "The characters glyph names stand for, as an encoding's /Differences names them.")

(defun glyph-character (name)
  "The text the glyph NAME (without its /) stands for: a known name, uniXXXX
or uXXXX (the Xs hex digits only); NIL when it is none of these."
  (flet ((hex-character (start)
           (let ((code (and (every (lambda (c) (digit-char-p c 16)) (subseq name start))
                            (parse-integer name :start start :radix 16))))
             (and code (< code #x110000) (not (<= #xD800 code #xDFFF)) (string (code-char code))))))
    (let ((known (gethash name *glyph-names*)))
      (cond (known (string known))
            ((and (= (length name) 7) (string= "uni" name :end2 3)) (hex-character 3))
            ((and (<= 5 (length name) 7) (char= #\u (char name 0))) (hex-character 1))))))

(defparameter *win-ansi-high*
  #(#x20AC nil #x201A #x192 #x201E #x2026 #x2020 #x2021 #x2C6 #x2030 #x160 #x2039 #x152 nil #x17D nil
    nil #x2018 #x2019 #x201C #x201D #x2022 #x2013 #x2014 #x2DC #x2122 #x161 #x203A #x153 nil #x17E #x178)
  "The characters WinAnsiEncoding has for the codes 128 to 159.")

(defparameter *mac-roman-high*
  #.(concatenate 'string "ÄÅÇÉÑÖÜáàâäãåçéèêëíìîïñóòôöõúùûü†°¢£§•¶ß®©™´¨≠ÆØ∞±≤≥¥µ∂∑∏π∫ªºΩæø¿¡¬√ƒ≈∆«»…"
                 (string (code-char #xA0)) ; no-break space
                 "ÀÃÕŒœ–—“”‘’÷◊ÿŸ⁄€‹›ﬁﬂ‡·‚„‰ÂÊÁËÈÍÎÏÌÓÔ"
                 (string (code-char #xF8FF)) ; the Apple logo, in a private place
                 "ÒÚÛÙıˆ˜¯˘˙˚¸˝˛ˇ")
  "The characters MacRomanEncoding has for the codes 128 to 255.")

(defparameter *standard-encoding-differences*
  '((39 . #x2019) (96 . #x2018) (161 . #xA1) (162 . #xA2) (163 . #xA3) (164 . #x2044) (165 . #xA5) (166 . #x192)
    (167 . #xA7) (168 . #xA4) (169 . #x27) (170 . #x201C) (171 . #xAB) (172 . #x2039) (173 . #x203A) (174 . #xFB01)
    (175 . #xFB02) (177 . #x2013) (178 . #x2020) (179 . #x2021) (180 . #xB7) (182 . #xB6) (183 . #x2022)
    (184 . #x201A) (185 . #x201E) (186 . #x201D) (187 . #xBB) (188 . #x2026) (189 . #x2030) (191 . #xBF)
    (193 . #x60) (194 . #xB4) (195 . #x2C6) (196 . #x2DC) (197 . #xAF) (198 . #x2D8) (199 . #x2D9) (200 . #xA8)
    (202 . #x2DA) (203 . #xB8) (205 . #x2DD) (206 . #x2DB) (207 . #x2C7) (208 . #x2014) (225 . #xC6) (227 . #xAA)
    (232 . #x141) (233 . #xD8) (234 . #x152) (235 . #xBA) (241 . #xE6) (245 . #x131) (248 . #x142) (249 . #xF8)
    (250 . #x153) (251 . #xDF))
  "The codes of the standard encoding (StandardEncoding) whose characters are
not the printable ASCII ones of the same code, each (CODE . CHARACTER CODE):
the curly quotes, the ligatures fi and fl, the accents and the rest above
160. Codes of neither are no character.")

(defun base-encoding (name)
  "The vector of 256 characters (or NIL) of the encoding NAME: WinAnsi,
MacRoman, else the standard one."
  (let ((table (make-array 256 :initial-element nil)))
    (loop for code from 32 below 127 do (setf (aref table code) (code-char code)))
    (cond ((equal name "/WinAnsiEncoding")
           (loop for code from 128 below 160
                 for c across *win-ansi-high*
                 when c
                 do (setf (aref table code) (code-char c)))
           (loop for code from 160 below 256 do (setf (aref table code) (code-char code))))
          ((equal name "/MacRomanEncoding")
           (loop for code from 128 below 256 for c across *mac-roman-high* do (setf (aref table code) c)))
          (t (loop for (code . character) in *standard-encoding-differences*
                   do (setf (aref table code) (code-char character)))))
    table))

(defparameter *unicode-map-most-codes* 131072
  "Codes a font's ToUnicode CMap is read for at most, all its ranges and
characters together: a font's codes of two octets are no more than 65,536,
and a map made to hold billions is read no further.")

(defun unicode-map (data)
  "The ToUnicode CMap DATA, decoded, as a hash table of code to text, and the
octets a code takes (1 or 2) as a second value; at most
*UNICODE-MAP-MOST-CODES* codes. A code of more than 4 octets, or a text of
more than 16, is passed over."
  (let ((map (make-hash-table)) (width nil) (left *unicode-map-most-codes*))
    (flet ((code (octets) (let ((v 0)) (loop for o across octets do (setf v (+ (* v 256) o))) v))
           (code-p (o) (and (typep o 'octets) (<= (length o) 4)))
           (target-p (o) (and (typep o 'octets) (<= (length o) 16)))
           (text (octets) (if (and (vectorp octets) (evenp (length octets)) (plusp (length octets)))
                              (utf-16-text octets :big-endian t)
                              (and (vectorp octets) (octets-latin-1 octets)))))
      (block reading
        (flet ((put (code target)
                 (when (minusp (decf left)) (return-from reading))
                 (setf (gethash code map) (text target))))
          (map-pdf-content
           (lambda (operator operands from end)
             (declare (ignore from end))
             (cond ((string= operator "endcodespacerange")
                    (let ((first (find-if (lambda (o) (typep o 'octets)) operands)))
                      (when first (setf width (length first)))))
                   ((string= operator "endbfchar")
                    (loop for (from to) on operands by #'cddr
                          when (and (code-p from) (target-p to))
                            do (put (code from) to)))
                   ((string= operator "endbfrange")
                    (loop for (low high to) on operands by #'cdddr
                          when (and (code-p low) (code-p high))
                            do (let ((start (code low)) (end (min (code high) (+ (code low) 65535))))
                                 (cond ((target-p to)
                                        ;; the target a big-endian number, raised by one for each code, carried into the
                                        ;; octets before
                                        (let ((base (code to)) (size (length to)))
                                          (loop for c from start to end for k from 0
                                                do (let ((target (make-array size :element-type '(unsigned-byte 8)))
                                                         (value (+ base k)))
                                                     (loop for j from (1- size) downto 0
                                                           do (setf (aref target j)
                                                                    (ldb (byte 8 (* 8 (- size 1 j))) value)))
                                                     (put c target)))))
                                       ((listp to)
                                        (loop for c from start to end for target in to
                                              when (target-p target) do (put c target)))))))))
           data :limit 200000))))
    (values map width)))

(defun two-octet-encoding-p (encoding)
  "True when ENCODING, what a font of two-octet codes (Type0) gives as its
/Encoding, is the name of one whose every code takes two octets: the codes as
they are (/Identity-H, /Identity-V), or one of the UCS-2 and UTF-16 ones."
  (and (stringp encoding) (or (uiop:string-suffix-p encoding "-H") (uiop:string-suffix-p encoding "-V"))
       (some (lambda (part) (search part encoding)) '("/Identity-" "UCS2" "UTF16"))
       t))

(defun read-to-unicode (pdf revision dict font)
  "Set FONT's UNICODE from the /ToUnicode map of its dictionary DICT in
REVISION of PDF, when it has one that can be read; a map of one-octet codes
makes a font of two-octet codes read one octet at a time, unless its own
/Encoding says each takes two (TWO-OCTET-ENCODING-P)."
  (let ((to-unicode (pdf-get dict "/ToUnicode")))
    (when (pdf-ref-p to-unicode)
      (let ((stream (revision-object pdf revision (second to-unicode))))
        (when stream
          (let ((data (decoded-data pdf stream :limit (* 4 1024 1024))))
            (when data
              (multiple-value-bind (map width) (ignore-errors (unicode-map data))
                (when map
                  (setf (font-unicode font) map)
                  (when (and width (font-two-octet font) (= width 1)
                             (not (two-octet-encoding-p (dref pdf revision dict "/Encoding"))))
                    (setf (font-two-octet font) nil)))))))))))

(defun read-cid-widths (pdf revision descendant font)
  "Set FONT's widths from the /W and /DW of DESCENDANT, the dictionary of
the font of two-octet codes it draws with, in REVISION of PDF: at most 65,536
widths in all, however the ranges of /W overlap; the rest are not read."
  (let ((w (dref pdf revision descendant "/W")) (left 65536))
    (setf (font-default-width font) (let ((d (dref pdf revision descendant "/DW"))) (if (realp d) d 1000)))
    (loop while (and (consp w) (plusp left))
          do (let ((first (deref pdf revision (pop w))) (next (deref pdf revision (pop w))))
               (cond ((and (integerp first) (listp next))
                      (unless (pdf-dictionary-p next)
                        (loop for c from first for item in next
                              while (plusp left)
                              do (let ((width (deref pdf revision item)))
                                   (when (realp width) (setf (gethash c (font-widths font)) width) (decf left))))))
                     ((and (integerp first) (integerp next) (realp (deref pdf revision (first w))))
                      (let ((width (deref pdf revision (pop w))))
                        (loop for c from first to next
                              while (plusp left)
                              do (setf (gethash c (font-widths font)) width) (decf left))))
                     (t (return)))))))

(defun symbolic-font-p (pdf revision descriptor)
  "True when the font DESCRIPTOR says its font is symbolic (its /Flags, read in
REVISION of PDF, hold 4 and not 32): its codes then name its own glyphs,
whatever encoding it gives."
  (let ((flags (and (pdf-dictionary-p descriptor) (dref pdf revision descriptor "/Flags"))))
    (and (integerp flags) (logtest flags 4) (not (logtest flags 32)))))

(defun font-program (pdf revision font)
  "The octets of FONT's file kept in REVISION of PDF (FONT-FILE), decoded, at
most 16 MiB; NIL for a font not kept in the file or one that cannot be read."
  (let* ((ref (font-file font))
         (object (and ref (revision-object pdf revision (second ref)))))
    (and object (decoded-data pdf object :limit (* 16 1024 1024)))))

(defun sfnt-table (data tag)
  "Where the table TAG (four letters, such as \"head\") of the TrueType or
OpenType font file DATA begins and how long it says it is, as two values;
NIL when DATA is no such file or holds no such table."
  (flet ((u16 (at) (+ (ash (aref data at) 8) (aref data (1+ at))))
         (u32 (at) (+ (ash (aref data at) 24) (ash (aref data (+ at 1)) 16) (ash (aref data (+ at 2)) 8)
                      (aref data (+ at 3)))))
    (when (and data (>= (length data) 12) (member (u32 0) (list #x00010000 #x4F54544F #x74727565))) ; 1.0, OTTO, true
      (loop for record from 12 below (min (length data) (+ 12 (* 16 (u16 4)))) by 16
            while (<= (+ record 16) (length data))
            when (loop for k below 4 always (= (aref data (+ record k)) (char-code (char tag k))))
              do (let ((at (u32 (+ record 8))) (size (u32 (+ record 12))))
                   (return (values at size)))))))

(defun unicode-cmap-p (data)
  "True when the TrueType font file DATA maps Unicode to its glyphs: its cmap
table holds a subtable for Windows Unicode (platform 3, encoding 1 or 10) or
for Unicode itself (platform 0)."
  (multiple-value-bind (at size) (sfnt-table data "cmap")
    (when (and at (>= size 4) (<= (+ at 4) (length data)))
      (let ((end (min (+ at size) (length data))))
        (flet ((u16 (k) (+ (ash (aref data k) 8) (aref data (1+ k)))))
          (loop for record from (+ at 4) below (min end (+ at 4 (* 8 (u16 (+ at 2))))) by 8
                thereis (and (<= (+ record 4) end)
                             (let ((platform (u16 record)) (encoding (u16 (+ record 2))))
                               (or (= platform 0) (and (= platform 3) (member encoding '(1 10))))))))))))

(defun encoding-names-glyphs-p (pdf revision font descriptor)
  "True when the WinAnsi or MacRoman encoding FONT's dictionary gives names
the glyphs it draws, in REVISION of PDF: its DESCRIPTOR does not mark it
symbolic, and it is no TrueType font kept in the file without a cmap from
Unicode (UNICODE-CMAP-P). Such a font is drawn by its codes alone, whatever
encoding it names, so a subset that numbers its glyphs afresh is honest."
  (and (not (symbolic-font-p pdf revision descriptor))
       (or (not (equal (font-subtype font) "TrueType"))
           (null (font-file font))
           (unicode-cmap-p (font-program pdf revision font)))))

(defun same-figure-or-letter-p (a b)
  "True unless the characters A and B are both figures (0 to 9) and differ,
or both letters of the Latin alphabet (a to z, either case) and differ."
  (flet ((figure-p (c) (char<= #\0 c #\9))
         (letter-p (c) (or (char<= #\a c #\z) (char<= #\A c #\Z))))
    (not (or (and (figure-p a) (figure-p b) (char/= a b))
             (and (letter-p a) (letter-p b) (char-not-equal a b))))))

(defun misnamed-codes (font table names)
  "The codes of FONT, a font of one-octet codes, that draw one figure and copy
as another, or draw one letter and copy as another: those whose glyph the
encoding names (NAMES, a vector of 256 of the glyph name from /Differences or
the name of the encoding given, NIL where it names none; TABLE, the
characters those stand for) as a figure or letter while the ToUnicode map
gives one other character for them. Each (CODE DRAWN COPIED NAME), DRAWN and
COPIED characters. A map giving several characters, or none, for a code, or
characters other than figures and letters, is passed over, as honest maps
give ligatures and symbols so."
  (let ((map (font-unicode font)))
    (when map
      (loop for code below 256
            for name = (aref names code)
            for drawn = (aref table code)
            for copied = (gethash code map)
            when (and name drawn copied (= (length copied) 1)
                      (not (same-figure-or-letter-p drawn (char copied 0))))
              collect (list code drawn (char copied 0) name)))))

(defun read-simple-encoding (pdf revision dict descriptor font)
  "Set FONT's table of characters, widths and scale from its dictionary DICT
and DESCRIPTOR in REVISION of PDF, for a font of one-octet codes: its
/Encoding and its /Differences, its /FirstChar and /Widths, the
/MissingWidth of its descriptor, and the /FontMatrix of a Type 3 font."
  (let ((encoding (dref pdf revision dict "/Encoding"))
        (first (dref pdf revision dict "/FirstChar"))
        (widths (dref pdf revision dict "/Widths")))
    (setf (font-table font)
          (let* ((base (cond ((stringp encoding) encoding)
                             ((pdf-dictionary-p encoding) (dref pdf revision encoding "/BaseEncoding"))))
                 (table (base-encoding base))
                 (names (make-array 256 :initial-element nil)))
            (when (and (member base '("/WinAnsiEncoding" "/MacRomanEncoding") :test #'equal)
                       (encoding-names-glyphs-p pdf revision font descriptor))
              (loop for code from 48 below 123 do (setf (aref names code) (subseq base 1))))
            (when (pdf-dictionary-p encoding)
              (let ((code 0))
                (dolist (value (pdf-array-items (dref pdf revision encoding "/Differences")))
                  (let ((item (deref pdf revision value)))
                    (cond ((integerp item) (setf code item))
                          ((and (name-text item) (< -1 code 256))
                           (setf (aref table code) (let ((c (glyph-character (name-text item)))) (and c (char c 0)))
                                 (aref names code) (name-text item))
                           (incf code)))))))
            (setf (font-misnamed font) (misnamed-codes font table names))
            table))
    (when (and (integerp first) (listp widths))
      (loop for c from first for item in widths repeat 256
            do (let ((width (deref pdf revision item)))
                 (when (realp width) (setf (gethash c (font-widths font)) width)))))
    (let ((missing (dref pdf revision descriptor "/MissingWidth")))
      (when (realp missing) (setf (font-default-width font) missing)))
    (when (name-p (dref pdf revision dict "/Subtype") "/Type3")
      (let ((matrix (numbers-of pdf revision (pdf-get dict "/FontMatrix"))))
        (when matrix (setf (font-scale font) (* 1000 (first matrix))))))))

(defun read-font (pdf revision value object)
  "The FONT the font VALUE (a reference or a dictionary) is, in REVISION, read
from its dictionary; OBJECT is the indirect object it refers to, or NIL. A
font whose map, widths or encoding cannot be read is given without them,
which is noted in PDF (NOTE)."
  (let* ((dict (if object (pdf-indirect-get object :value) (deref pdf revision value)))
         (subtype (dref pdf revision dict "/Subtype"))
         (base-name (let ((b (dref pdf revision dict "/BaseFont")))
                      (if (stringp b) (subseq b (min 1 (length b))) "")))
         (plus (position #\+ base-name))
         (descendant (and (name-p subtype "/Type0")
                          (deref pdf revision (first (pdf-array-items (dref pdf revision dict "/DescendantFonts"))))))
         (descriptor (dref pdf revision (or descendant dict) "/FontDescriptor"))
         (font (make-font :number (and object (second value))
                          :base (if (and plus (= plus 6)) (subseq base-name 7) base-name)
                          :subset (and plus (= plus 6) (subseq base-name 0 6))
                          :subtype (name-text subtype)
                          :embedded (and (pdf-dictionary-p descriptor)
                                         (some (lambda (k) (pdf-get descriptor k))
                                               '("/FontFile" "/FontFile2" "/FontFile3"))
                                         t)
                          :file (and (pdf-dictionary-p descriptor)
                                     (find-if #'pdf-ref-p
                                              (mapcar (lambda (k) (pdf-get descriptor k))
                                                      '("/FontFile2" "/FontFile3" "/FontFile"))))
                          :two-octet (name-p subtype "/Type0"))))
    ;; a map, widths or an encoding the file's values make fail leave the font without them, and that is said
    (handler-case
        (progn (read-to-unicode pdf revision dict font)
               (if (font-two-octet font)
                   (read-cid-widths pdf revision descendant font)
                   (read-simple-encoding pdf revision dict descriptor font)))
      (error (e)
        (note pdf "In revision ~d, the font ~a~@[ (object ~d)~] could not be read whole: ~a"
              (1+ (revision-index revision)) (font-base font) (font-number font)
              (shorten-string (princ-to-string e) 160 :one-line t))))
    font))

(defun font-of (pdf revision value)
  "The FONT the font VALUE (a reference or a dictionary) is, in REVISION: read
once for each set of the objects its reading follows (its dictionary, its
encoding, widths, ToUnicode map, descriptor and descendant), so that a
revision in which any of them is another reads its own."
  (let ((key (or (pdf-ref-p value) value))
        (cache (kept-for-pdf (pdf :fonts) (make-hash-table :test 'eql))))
    (or (loop for (font . read) in (gethash key cache)
              when (every (lambda (pair) (same-object-p (cdr pair) (revision-object pdf revision (car pair)))) read)
                return font)
        (let* ((*objects-read* (list '()))
               (font (read-font pdf revision value (and (pdf-ref-p value)
                                                        (revision-object pdf revision (second value))))))
          (push (cons font (remove-duplicates (car *objects-read*) :key #'car :from-end t)) (gethash key cache))
          font))))

(defun font-code-text (font code)
  "The text CODE stands for in FONT: by its ToUnicode map, else by its
encoding for a code below 256; NIL when neither gives one."
  (or (and (font-unicode font) (gethash code (font-unicode font)))
      (let ((table (font-table font)))
        (and table (< code 256) (aref table code)
             (aref (or (font-texts font)
                       (setf (font-texts font) (map 'simple-vector (lambda (c) (and c (string c))) table)))
                   code)))))

(defun font-codes (font octets)
  "The character codes OCTETS hold in FONT, each (CODE . TEXT): TEXT by
FONT-CODE-TEXT, else the code in hex (<0041>)."
  (let ((step (if (font-two-octet font) 2 1)))
    (loop for i from 0 to (- (length octets) step) by step
          collect (let ((code (if (= step 2) (+ (* 256 (aref octets i)) (aref octets (1+ i))) (aref octets i))))
                    (cons code (or (font-code-text font code)
                                   (if (= step 2) (format nil "<~4,'0x>" code) (format nil "<~2,'0x>" code))))))))

;;; Drawing followed

(defstruct (mark (:copier nil))
  "What a page draws: KIND :text, :fill or :image. TEXT, the text shown, a
picture's name, or for a filled shape \"rectangle\" when it is one square to the
page, \"shading\" for what a shading paints (SHADING-REGION). X0 Y0 X1 Y1, its
box on the page (a text's from its baseline to its top). FONT, the FONT. SIZE,
its height in points as it shows. MODE, its text render mode. COLOUR, its colour
as (red green blue), each 0 to 1, or NIL when not known. ALPHA, its opacity.
STREAM, which of the page's content streams draws it (from 0). ORDER, its place
in the drawing. SHOWS and SINGLES, how many text-showing operators it took and
how many of those showed one character. WIDE, how many spaces within it were
made by moving the text on (TJ's spacings), not by space characters. SQUEEZE,
how much wider (above 1) or narrower its characters are set than their font
draws them at its height (the horizontal scale and the text matrix). SPACING,
the space put after each character, in sizes. CLIPPED, true when it lies outside
what is clipped to, for a picture when any of it does, :WHOLE when all of it
does. HIDDEN, true when it is in a layer that is off. ACTUAL, the text a tag
says it stands for. DICT, a picture's dictionary. OBJECT, a picture's object
number. SOURCE is the object number of the stream whose operators draw it (a
content stream, or a form's), FROM and TO where those operators are in its
decoded octets, COLOUR-AT where the operator setting its colour is there (FROM .
TO), or NIL. MCID, the number of the marked content it lies within, as the
innermost tag giving one says (/MCID), by which a tagged PDF's structure tree
names it, or NIL. BLOCK, which of the outermost q ... Q blocks of what it is
drawn by it lies in, counted from 1, or NIL for one drawn outside any. OUTLINE,
for a filled shape that could hide what is beneath (at least 0.9 opaque, painted
over it as it is, under no blend mode but Normal and no soft mask), the outline
it fills (OUTLINE-OF), and CLIPS, the outlines it is clipped to. FRAME, for a
run of text, a vector of where its baseline begins, the step along the baseline
to where it ends, and the step up the full height of its characters, each x and
y on the page. STOPS, where each character of TEXT begins and ends along the
baseline, as fractions of it, two single-floats for each. STROKE, for a filled
shape outlined as it is filled (B, b), the colour of its outline, STROKE-ALPHA
its opacity and STROKE-WIDTH its width on the page, in points. MATRIX, for a
picture, the first four numbers of the matrix its unit square is drawn with (A B
C D): how it is scaled, flipped and turned. STRIPS, for a picture joined from
strips drawn one under the next (JOINED-STRIPS), each strip as (MARK ROW
HEIGHT), its first row in the joined picture and its rows, in the order of the
joined picture's rows; its OBJECT is then the first strip's. REFUSED, for strips
found to run together but not joined, why not, in words: they are then read one
by one, as pictures of their own. NUDGES, for a run of text moved on between its
characters (TJ's numbers), how far the text was moved on after each character of
TEXT beyond what its font's width and the spacing give, in thousandths of the
size, to the right above 0; a space TEXT holds for such a move between words has
the move as its own. NIL when nothing was moved on. DRAWN, for a run of text in
a font some of whose codes draw one figure or letter and copy as another
\(FONT-MISNAMED), the text its glyphs draw; else NIL. SHOWN, for a run of text,
where the operator showing it begins and where it ends, each (NUMBER . PLACE):
the object number of a stream and the place in its decoded octets."
  kind text x0 y0 x1 y1 font (size 0) (mode 0) colour (alpha 1) (stream 0) (order 0)
  (shows 1)
  (singles 0)
  (wide 0)
  (squeeze 1)
  (spacing 0)
  clipped
  hidden
  actual
  dict
  object
  source
  from
  to
  colour-at
  mcid
  block
  outline clips frame stops stroke (stroke-alpha 1) stroke-width matrix strips refused nudges drawn shown)

(setf (documentation 'mark-p 'function) "True when OBJECT is a MARK.")

(defun invisible-text-p (mark)
  "True when the text MARK is drawn in render mode 3 or 7, never seen: as
text recognition lays its words over a scan, or as text is hidden."
  (member (mark-mode mark) '(3 7)))

(declaim (inline mark-width mark-height))

(defun mark-width (mark)
  "The width of MARK's box on the page, in points."
  (- (mark-x1 mark) (mark-x0 mark)))

(defun mark-height (mark)
  "The height of MARK's box on the page, in points."
  (- (mark-y1 mark) (mark-y0 mark)))

(defun place-label (source from fonts)
  "Where text is drawn, in the words the drawing of objects and the findings
share, made of the object SOURCE (a content stream or form), @FROM where in its
decoded octets the operators drawing it begin, and FONTS, its font objects:
4 @539 font 8."
  (format nil "~d~@[ @~d~]~@[ font ~{~d~^, ~}~]" source from (sort (copy-list fonts) #'<)))

(defun mark-place (mark)
  "Where MARK, a run of text, is drawn (PLACE-LABEL); NIL when not known."
  (and (mark-source mark)
       (place-label (mark-source mark) (mark-from mark)
                    (let ((n (and (mark-font mark) (font-number (mark-font mark))))) (and n (list n))))))

(defstruct (state (:copier copy-state))
  "The graphics state while a page's content is followed: CTM, FILL, STROKE,
FILL-SPACE and STROKE-SPACE (COLOUR-SPACE, NIL for a device's own). ALPHA and
STROKE-ALPHA, LINE-WIDTH (in the units of the CTM), BLENDED (true under a
blend mode other than Normal or Compatible), MASKED (true under a soft
mask), CLIP (a box, or NIL), CLIPS (the outlines clipped to, OUTLINE-OF),
FONT, SIZE, CHARACTER-SPACING, WORD-SPACING, SCALE, LEADING, MODE and RISE.
FILL-AT and STROKE-AT, where the operators setting the colours are, each
\(SOURCE FROM . TO), or NIL."
  (ctm (list 1 0 0 1 0 0))
  (fill (list 0 0 0))
  (stroke (list 0 0 0))
  fill-space
  stroke-space
  (alpha 1)
  (stroke-alpha 1)
  (line-width 1)
  blended
  masked
  clip
  (clips '())
  font (size 0) (character-spacing 0) (word-spacing 0) (scale 1) (leading 0) (mode 0) (rise 0) fill-at stroke-at)

(setf (documentation 'state-p 'function) "True when OBJECT is a STATE."
      (documentation 'copy-state 'function) "A copy of a STATE, for q to keep and Q to bring back.")

(defun coordinate-bounded (x)
  "The real X as a double-float, no further from 0 than *FARTHEST-COORDINATE*."
  (float (max (- *farthest-coordinate*) (min *farthest-coordinate* x)) 1d0))

(defun matrix-times (m n)
  "The matrix M times the matrix N, each (a b c d e f) as a PDF writes them,
each entry bounded (COORDINATE-BOUNDED)."
  (destructuring-bind (a b c d e f) m
    (destructuring-bind (a2 b2 c2 d2 e2 f2) n
      (list (coordinate-bounded (+ (* a a2) (* b c2))) (coordinate-bounded (+ (* a b2) (* b d2)))
            (coordinate-bounded (+ (* c a2) (* d c2))) (coordinate-bounded (+ (* c b2) (* d d2)))
            (coordinate-bounded (+ (* e a2) (* f c2) e2)) (coordinate-bounded (+ (* e b2) (* f d2) f2))))))

(defun translated (m dx dy)
  "The matrix M, (a b c d e f) as a PDF writes it, moved by DX DY in its own
units: (1 0 0 1 DX DY) times M, its new entries bounded
\(COORDINATE-BOUNDED), its first four the same, so that text moved on along its
line makes no more than it must."
  (destructuring-bind (a b c d e f) m
    (list a b c d (coordinate-bounded (+ (* dx a) (* dy c) e)) (coordinate-bounded (+ (* dx b) (* dy d) f)))))

(defun apply-matrix (m x y)
  "The point X Y moved by the matrix M, as two values, each bounded (COORDINATE-BOUNDED)."
  (destructuring-bind (a b c d e f) m
    (values (coordinate-bounded (+ (* a x) (* c y) e)) (coordinate-bounded (+ (* b x) (* d y) f)))))

(defun matrix-p (value)
  "True when VALUE is a matrix: six numbers."
  (and (listp value) (= (length value) 6) (every #'realp value)))

(defun colour-of (operands)
  "The colour OPERANDS give (one grey, three red green blue, four cyan magenta
yellow black), as (red green blue), each 0 to 1; NIL for another kind. Each
operand is held to 0 to 1 first, as readers draw it."
  (let ((numbers (mapcar (lambda (x) (max 0 (min 1 x))) (remove-if-not #'realp operands))))
    (case (length numbers)
      (1 (let ((g (first numbers))) (list g g g)))
      (3 numbers)
      (4 (destructuring-bind (c m y k) numbers
           (list (* (- 1 c) (- 1 k)) (* (- 1 m) (- 1 k)) (* (- 1 y) (- 1 k)))))
      (t nil))))

(defun palette-octets (pdf revision lookup size &optional holders)
  "The octets of LOOKUP, the table of an /Indexed colour space as written there:
a stream's decoded octets, or a string's when it holds SIZE octets at least;
else NIL. A string is read again as the file writes it, from the object it is
written in, LOOKUP's own or one of HOLDERS (object numbers, or a function giving
them, called only when needed), so that octets that look like the mark of UTF-16
or UTF-8 are not read as text; one found in none of them is taken an octet a
character when it can be. A string's octets are kept for PDF, so that a page
setting its colour space many times reads them once."
  (let* ((number (pdf-ref-p lookup))
         (object (and number (revision-object pdf revision number)))
         (value (deref pdf revision lookup))
         (octets (cond ((and object (pdf-indirect-get object :stream-start))
                        (return-from palette-octets (decoded-data pdf object)))
                       ((stringp value)
                        ;; kept for the PDF read; a palette read of no PDF, as a test does, kept nowhere
                        (let ((kept (if pdf (kept-for-pdf (pdf :palettes) (make-hash-table :test 'eq))
                                        (make-hash-table :test 'eq))))
                          (multiple-value-bind (octets there) (gethash value kept)
                            (if there
                                octets
                                (setf (gethash value kept)
                                      (or (if number
                                              (let ((raw (raw-object-value pdf revision number)))
                                                (and (vectorp raw) raw))
                                              (loop for holder in (if (functionp holders) (funcall holders) holders)
                                                    for cooked = (let ((o (revision-object pdf revision holder)))
                                                                   (and o (pdf-indirect-get o :value)))
                                                    for raw = (and cooked
                                                                   (raw-twin cooked
                                                                             (raw-object-value pdf revision holder)
                                                                             value))
                                                    when (vectorp raw) return raw))
                                          (and (every (lambda (c) (< (char-code c) 256)) value)
                                               (map 'octets #'char-code value)))))))))))
    (and octets (>= (length octets) size) octets)))

(defun colour-space (pdf revision value lookup &optional (depth 0))
  "VALUE, a colour space as a content stream names it or a resource gives it,
as a list: (:DEVICE N), N components read as grey, red green blue, or cyan
magenta yellow black; (:SEPARATION NAME ALTERNATE FUNCTION) and (:DEVICEN
NAMES ALTERNATE FUNCTION), colorants and the space and function that show
them; (:LAB WHITE RANGE); (:INDEXED BASE HIGHEST OCTETS), OCTETS the
palette's (PALETTE-OCTETS); (:PATTERN BASE). LOOKUP, called with a resource
kind and a name, gives what the page's resources name so, and called with
:HOLDERS, the numbers of the objects those resources may be written in. NIL
when not known."
  (let ((written value) (value (deref pdf revision value)))
    (cond ((> depth 4) nil)
          ((stringp value)
           (cond ((member value '("/DeviceGray" "/G" "/CalGray") :test #'string=) (list :device 1))
                 ((member value '("/DeviceRGB" "/RGB" "/CalRGB") :test #'string=) (list :device 3))
                 ((member value '("/DeviceCMYK" "/CMYK") :test #'string=) (list :device 4))
                 ((string= value "/Pattern") (list :pattern nil))
                 (t (let ((named (funcall lookup "/ColorSpace" value)))
                      (and named (colour-space pdf revision named lookup (1+ depth)))))))
          ((and (consp value) (not (pdf-dictionary-p value)))
           (let* ((items (pdf-array-items value)) (kind (deref pdf revision (first items))))
             (flet ((inner (v) (colour-space pdf revision v lookup (1+ depth))))
               (cond ((name-p kind "/ICCBased")
                      (let* ((object (and (pdf-ref-p (second items))
                                          (revision-object pdf revision (pdf-ref-p (second items)))))
                             (n (dref pdf revision (and object (pdf-indirect-get object :value)) "/N")))
                        (and (member n '(1 3 4)) (list :device n))))
                     ((name-p kind "/CalGray") (list :device 1))
                     ((name-p kind "/CalRGB") (list :device 3))
                     ((name-p kind "/Lab") (let ((d (deref pdf revision (second items))))
                                             (list :lab (numbers-of pdf revision (pdf-get d "/WhitePoint"))
                                                   (numbers-of pdf revision (pdf-get d "/Range")))))
                     ((name-p kind "/Separation") (list :separation (deref pdf revision (second items))
                                                        (inner (third items))
                                                        (deref pdf revision (fourth items))))
                     ((name-p kind "/DeviceN") (list :devicen (mapcar (lambda (v) (deref pdf revision v))
                                                                      (pdf-array-items (deref pdf
                                                                                              revision
                                                                                              (second items))))
                                                     (inner (third items)) (deref pdf revision (fourth items))))
                     ((or (name-p kind "/Indexed") (name-p kind "/I"))
                      (let* ((base (inner (second items)))
                             (highest (deref pdf revision (third items)))
                             (width (case (first base) (:device (second base)) (:lab 3) (t nil))))
                        (list :indexed base highest
                              (and width (typep highest '(integer 0 255))
                                   (palette-octets pdf revision (fourth items) (* width (1+ highest))
                                                   (lambda ()
                                                     (let ((own (pdf-ref-p written)))
                                                       (if own
                                                           (cons own (funcall lookup :holders nil))
                                                           (funcall lookup :holders nil)))))))))
                     ((name-p kind "/Pattern") (list :pattern (and (second items) (inner (second items)))))
                     (t (and (stringp kind) (= (length items) 1) (inner kind)))))))
          (t nil))))

(defun domain-clamped (pdf revision f x)
  "X taken within the /Domain of F, a function's dictionary, 0 to 1 when it
gives none."
  (destructuring-bind (&optional (low 0) (high 1) &rest more) (numbers-of pdf revision (pdf-get f "/Domain"))
    (declare (ignore more))
    (max low (min high x))))

(defun tint-function-output (pdf revision function inputs &optional (depth 0))
  "What the tint transform FUNCTION gives for INPUTS (numbers), as a list of
numbers. A function of type 2 (an exponential between C0 and C1) is worked
out. One of type 3 (functions stitched together) is worked out by the one
whose part X falls in. One of type 0 of one input (a table of samples, read
as data) is worked out at the sample nearest. The result is NIL for another
kind, or for functions stitched more than four deep (DEPTH, how deep this
one is). X is taken within the function's /Domain, and a result too large to
work out is NIL."
  (let ((f (deref pdf revision function)) (x (first inputs)))
    (cond ((not (realp x)) nil)
          ((and (pdf-dictionary-p f) (eql (deref pdf revision (pdf-get f "/FunctionType")) 2))
           (let ((c0 (if (pdf-get f "/C0") (numbers-of pdf revision (pdf-get f "/C0")) (list 0)))
                 (c1 (if (pdf-get f "/C1") (numbers-of pdf revision (pdf-get f "/C1")) (list 1)))
                 (n (dref pdf revision f "/N")))
             (when (and (realp n) c0 (= (length c0) (length c1)))
               (handler-case
                   (let* ((x (domain-clamped pdf revision f x))
                          (p (if (and (<= x 0) (<= n 0)) 0d0 (expt (float (max 0 x) 1d0) (float n 1d0)))))
                     (mapcar (lambda (a b) (+ a (* p (- b a)))) c0 c1))
                 (arithmetic-error () nil)))))
          ((and (pdf-dictionary-p f) (eql (deref pdf revision (pdf-get f "/FunctionType")) 3) (< depth 4))
           (stitched-output pdf revision f x (1+ depth)))
          ((and (pdf-ref-p function) (pdf-dictionary-p f) (eql (deref pdf revision (pdf-get f "/FunctionType")) 0))
           (sampled-output pdf revision (revision-object pdf revision (second function)) f x)))))

(defun stitched-output (pdf revision f x depth)
  "What the function F of type 3 (its dictionary: functions stitched
together, /Bounds between them, /Encode giving each its inputs) gives for
X, as a list of numbers, DEPTH deep among functions stitched; NIL when it
cannot be worked out."
  (flet ((numbers (key) (numbers-of pdf revision (pdf-get f key))))
    (let* ((domain (numbers "/Domain")) (bounds (numbers "/Bounds")) (encode (numbers "/Encode"))
           (functions (pdf-array-items (deref pdf revision (pdf-get f "/Functions")))))
      (when (and (= (length domain) 2) functions (= (length bounds) (1- (length functions)))
                 (= (length encode) (* 2 (length functions))))
        (let* ((x (max (first domain) (min (second domain) x)))
               (k (or (position-if (lambda (b) (< x b)) bounds) (length bounds)))
               (low (if (zerop k) (first domain) (nth (1- k) bounds)))
               (high (if (= k (length bounds)) (second domain) (nth k bounds)))
               (e0 (nth (* 2 k) encode)) (e1 (nth (1+ (* 2 k)) encode)))
          (tint-function-output pdf revision (nth k functions)
                                (list (if (= high low) e0 (+ e0 (* (- x low) (/ (- e1 e0) (- high low))))))
                                depth))))))

(defun sampled-output (pdf revision object f x)
  "What the sampled function F (type 0, its dictionary; OBJECT its stream)
of one input gives for X, as a list of numbers: the sample nearest where X
falls, of 8 or 16 bits, decoded; NIL when it is not of that kind, its
samples would take more than *PALIMPSEST-LARGEST-STREAM* octets, or they
cannot be read."
  (flet ((numbers (key) (numbers-of pdf revision (pdf-get f key))))
    (let* ((size (numbers "/Size")) (range (numbers "/Range")) (domain (or (numbers "/Domain") (list 0 1)))
           (bits (deref pdf revision (pdf-get f "/BitsPerSample")))
           (outputs (floor (length range) 2))
           (encode (or (numbers "/Encode") (and size (list 0 (1- (first size))))))
           (decode (or (numbers "/Decode") range)))
      (when (and object size (= (length size) 1) (integerp (first size)) (plusp (first size)) (member bits '(8 16))
                 (plusp outputs) (>= (length decode) (* 2 outputs))
                 (>= (length domain) 2) (>= (length encode) 2) (every #'realp domain) (every #'realp encode)
                 (every #'realp decode) (/= (first domain) (second domain))
                 (<= (* (first size) outputs (/ bits 8)) *palimpsest-largest-stream*))
        (let* ((data (decoded-data pdf object :limit (* (first size) outputs (/ bits 8))))
               (at (min (1- (first size))
                        (max 0
                             (round (+ (first encode) (* (- (max (first domain) (min (second domain) x)) (first domain))
                                                        (/ (- (second encode) (first encode))
                                                           (- (second domain) (first domain)))))))))
               (width (/ bits 8)) (most (1- (expt 2 bits))))
          (when (and data (<= (* (1+ at) outputs width) (length data)))
            (loop for k below outputs
                  for offset = (* (+ (* at outputs) k) width)
                  for sample = (if (= bits 8) (aref data offset) (+ (* 256 (aref data offset)) (aref data (1+ offset))))
                  collect (+ (nth (* 2 k) decode)
                             (* sample (/ (- (nth (1+ (* 2 k)) decode) (nth (* 2 k) decode)) most))))))))))

(defun function-breaks (pdf revision function from to)
  "Where the colours of FUNCTION, between FROM and TO, may turn: FROM and TO,
and for a function of type 3 (functions stitched together) the bounds
between them, each a little to either side, as numbers."
  (let ((f (deref pdf revision function)))
    (append (list from to)
            (when (and (pdf-dictionary-p f) (eql (deref pdf revision (pdf-get f "/FunctionType")) 3))
              (loop for b in (numbers-of pdf revision (pdf-get f "/Bounds"))
                    when (< (min from to) b (max from to))
                      append (let ((step (/ (abs (- to from)) 1000))) (list (- b step) (+ b step))))))))

(defun shading-colour (pdf revision shading lookup)
  "The colour a SHADING (its dictionary) paints, as (red green blue), each 0
to 1, for a shading whose function (or functions, one a component) is of
the kinds TINT-FUNCTION-OUTPUT works out. It takes the colours at the ends
of its /Domain and, for functions stitched together, at the ends of each,
worked out. The result is white when all are white or nearly (NEARLY-WHITE-P),
else the darkest of those not white. It is NIL when any is not known.
LOOKUP gives the page's resources, as for COLOUR-SPACE."
  (let* ((shading (deref pdf revision shading))
         (space (and (pdf-dictionary-p shading) (colour-space pdf revision (pdf-get shading "/ColorSpace") lookup)))
         (written (and space (pdf-get shading "/Function")))
         (function (deref pdf revision written))
         ;; each as written, so that a function kept as a stream is found by its object
         (functions (cond ((pdf-dictionary-p function) (list written))
                          ((consp function) (pdf-array-items function))))
         (domain (let ((d (numbers-of pdf revision (pdf-get shading "/Domain"))))
                   (if (= (length d) 2) d (list 0 1)))))
    (when functions
      (flet ((at (x)
               (let ((outputs (loop for f in functions
                                    for out = (tint-function-output pdf revision f (list x))
                                    unless out return nil
                                    append out)))
                 (and outputs (colour-in pdf revision space outputs lookup)))))
        (let ((colours (mapcar #'at (remove-duplicates
                                     (loop for f in functions
                                           append (function-breaks pdf revision f (first domain) (second domain)))))))
          (when (every #'identity colours)
            (let ((shown (remove-if #'nearly-white-p colours)))
              (if shown
                  (reduce (lambda (a b) (if (< (reduce #'+ a) (reduce #'+ b)) a b)) shown)
                  (list 1 1 1)))))))))

(defun clip-polygon (polygon a b c)
  "The convex POLYGON, a list of points (X . Y), cut to the side of the line
A x + B y + C = 0 where A x + B y + C is 0 or more."
  (let ((out '()))
    (loop for (p . rest) on polygon
          for q = (if rest (first rest) (first polygon))
          for fp = (+ (* a (car p)) (* b (cdr p)) c) and fq = (+ (* a (car q)) (* b (cdr q)) c)
          do (when (>= fp 0) (push p out))
             (when (< (* fp fq) 0)
               (let ((u (/ fp (- fp fq))))
                 (push (cons (+ (car p) (* u (- (car q) (car p)))) (+ (cdr p) (* u (- (cdr q) (cdr p))))) out))))
    (nreverse out)))

(defun convex-outline-p (points)
  "True when POINTS, a closed outline as (X . Y), turns one way only."
  (let ((sign 0) (closed (append points (list (first points) (second points)))))
    (loop for (p q r) on closed
          while r
          do (let ((cross (- (* (- (car q) (car p)) (- (cdr r) (cdr q))) (* (- (cdr q) (cdr p)) (- (car r) (car q))))))
               (cond ((zerop cross))
                     ((zerop sign) (setf sign (signum cross)))
                     ((/= sign (signum cross)) (return-from convex-outline-p nil)))))
    t))

(defun convex-overlap (polygon outline)
  "Where the convex POLYGON and the convex OUTLINE, each a list of points
\(X . Y) going round one way or the other, overlap, as such a list: the one
of more points cut along each edge of the other (CLIP-POLYGON), so that a
long outline is walked once for each edge of a short one. NIL when either
has fewer than three points."
  (when (or (< (length polygon) 3) (< (length outline) 3))
    (return-from convex-overlap nil))
  (multiple-value-bind (cut edges) (if (> (length outline) (length polygon))
                                       (values outline polygon)
                                       (values polygon outline))
    ;; the side of each edge the edges' outline lies on
    (let ((turn (let ((area 0))
                  (loop for (p . rest) on edges
                        for q = (if rest (first rest) (first edges))
                        do (incf area (- (* (car p) (cdr q)) (* (car q) (cdr p)))))
                  (if (minusp area) -1 1))))
      (loop for (p . rest) on edges
            for q = (if rest (first rest) (first edges))
            for k from 0
            while cut
            do (when (zerop (mod k 256)) (job-check-stop))
               (let ((a (* turn (- (cdr p) (cdr q)))) (b (* turn (- (car q) (car p)))))
                 (setf cut (clip-polygon cut a b (- (+ (* a (car p)) (* b (cdr p))))))))
      cut)))

(defun shading-region (pdf revision shading ctm box clips)
  "Where a SHADING (its dictionary) drawn by sh paints, as a convex outline, a
list of points (X . Y) on the page. The outline lies within BOX, the box
clipped to, and within each of CLIPS (outlines clipped to, OUTLINE-OF) that
is one convex subpath. For an axial shading (type 2) it lies between the
lines across its axis at its two ends, past an end only where /Extend says
so. For a radial one (type 3) extended at neither end, it lies within the
box round its two circles. Either lies within the shading's own /BBox, when
it gives one. NIL when it paints nothing there, or how far it reaches is not
worked out here (another kind, or a radial one extended). CTM places the
shading's space on the page."
  (let* ((shading (deref pdf revision shading))
         (type (deref pdf revision (pdf-get shading "/ShadingType")))
         (coords (numbers-of pdf revision (pdf-get shading "/Coords")))
         (bounds (box-of pdf revision (pdf-get shading "/BBox")))
         (extend (mapcar (lambda (v) (deref pdf revision v))
                         (pdf-array-items (deref pdf revision (pdf-get shading "/Extend")))))
         (polygon (destructuring-bind (x0 y0 x1 y1) box (list (cons x0 y0) (cons x1 y0) (cons x1 y1) (cons x0 y1)))))
    (flet ((page (x y) (multiple-value-bind (px py) (apply-matrix ctm x y) (cons px py))))
      (case type
        (2 (unless (= (length coords) 4) (return-from shading-region nil))
         (destructuring-bind (ax ay bx by) coords
           (let* ((a (page ax ay)) (b (page bx by))
                  (dx (- (car b) (car a))) (dy (- (cdr b) (cdr a))))
             (when (zerop (+ (* dx dx) (* dy dy))) (return-from shading-region nil))
             ;; before its start only when extended there, past its end likewise
             (unless (pdf-true-p (first extend))
               (setf polygon (clip-polygon polygon dx dy (- (+ (* dx (car a)) (* dy (cdr a)))))))
             (unless (pdf-true-p (second extend))
               (setf polygon (clip-polygon polygon (- dx) (- dy) (+ (* dx (car b)) (* dy (cdr b)))))))))
        (3 (if (and (= (length coords) 6) (notany #'pdf-true-p extend))
               (destructuring-bind (ax ay ar bx by br) coords
                 (let* ((corners (loop for (x y r) in (list (list ax ay ar) (list bx by br))
                                       append (loop for (sx sy) in '((-1 -1) (1 -1) (1 1) (-1 1))
                                                    collect (page (+ x (* sx (abs r))) (+ y (* sy (abs r)))))))
                        (x0 (reduce #'min corners :key #'car)) (x1 (reduce #'max corners :key #'car))
                        (y0 (reduce #'min corners :key #'cdr)) (y1 (reduce #'max corners :key #'cdr)))
                   (setf polygon (clip-polygon polygon 1 0 (- x0)))
                   (setf polygon (clip-polygon polygon -1 0 x1))
                   (setf polygon (clip-polygon polygon 0 1 (- y0)))
                   (setf polygon (clip-polygon polygon 0 -1 y1))))
               (return-from shading-region nil)))
        (t (return-from shading-region nil)))
      (when bounds
        (destructuring-bind (x0 y0 x1 y1) bounds
          (setf polygon (convex-overlap polygon (list (page x0 y0) (page x1 y0) (page x1 y1) (page x0 y1)))))))
    ;; within each convex outline clipped to
    (dolist (clip clips)
      (let ((subpaths (rest clip)))
        (when (= (length subpaths) 1)
          (let* ((v (first subpaths))
                 (points (loop for k from 0 below (1- (length v)) by 2 collect (cons (aref v k) (aref v (1+ k))))))
            (when (and (>= (length points) 3) (convex-outline-p points))
              (setf polygon (convex-overlap polygon points)))))))
    (and (>= (length polygon) 3) polygon)))

(defun lab-colour (l a b)
  "The CIE L*a*b* colour L A B as (red green blue), each 0 to 1, in sRGB: the
colour moved to sRGB's own white point (D65), so that L 100 with a and b 0
is white whatever the white point it was given under."
  (flet ((back (u) (if (> u 6/29) (expt u 3) (* 3 (expt 6/29 2) (- u 4/29))))
         (gamma (u)
           (let ((u (max 0 (min 1 u)))) (if (<= u 0.0031308) (* 12.92 u) (- (* 1.055 (expt u (/ 2.4))) 0.055)))))
    (let* ((fy (/ (+ l 16) 116)) (fx (+ fy (/ a 500))) (fz (- fy (/ b 200)))
           (x (* 0.9505 (back fx))) (y (back fy)) (z (* 1.089 (back fz))))
      (list (gamma (+ (* 3.2406 x) (* -1.5372 y) (* -0.4986 z)))
            (gamma (+ (* -0.9689 x) (* 1.8758 y) (* 0.0415 z)))
            (gamma (+ (* 0.0557 x) (* -0.2040 y) (* 1.0570 z)))))))

(defun pattern-colour (pdf revision value)
  "The one colour a pattern VALUE paints, when it paints one alone: a tiling
pattern that colours itself, all of whose fills are of one colour set by g,
rg or k, one of them a rectangle covering its whole tile (/BBox); NIL else.
Read once for each pattern object, its octets counted among those decoded
\(SPEND-DECODED), however many times a page paints with it."
  (let* ((number (pdf-ref-p value))
         (object (and number (revision-object pdf revision number)))
         (kept (kept-for-pdf (pdf :pattern-colours) (make-hash-table :test 'eq))))
    (when object
      (multiple-value-bind (colour found) (gethash object kept)
        (if found
            colour
            (setf (gethash object kept) (pattern-object-colour pdf revision object)))))))

(defun pattern-object-colour (pdf revision object)
  "The one colour the pattern OBJECT paints (PATTERN-COLOUR), read."
  (let ((dict (pdf-indirect-get object :value)))
    (when (and dict (eql (dref pdf revision dict "/PatternType") 1) (eql (dref pdf revision dict "/PaintType") 1))
      (let ((data (let ((data (and (pdf-indirect-get object :stream-start) (decoded-data pdf object))))
                    (and data (spend-decoded pdf (length data)) data)))
            (tile (numbers-of pdf revision (pdf-get dict "/BBox")))
            (colour (list 0 0 0)) (colours '()) (whole nil) (rectangles '()) (other nil))
        (when (and data (= (length tile) 4))
          (map-pdf-content (lambda (operator operands from end)
                             (declare (ignore from end))
                             (cond ((member operator '("g" "rg" "k") :test #'string=)
                                    (setf colour (colour-of operands)))
                                   ((member operator '("cs" "sc" "scn" "sh" "Do" "BI") :test #'string=) (setf other t))
                                   ((string= operator "re") (push operands rectangles))
                                   ((member operator '("f" "F" "f*" "B" "B*" "b" "b*") :test #'string=)
                                    (pushnew colour colours :test #'equal)
                                    (when (some (lambda (r) (and (= (length r) 4) (every #'realp r)
                                                                 (<= (min (first r) (+ (first r) (third r)))
                                                                     (min (first tile) (third tile)))
                                                                 (<= (min (second r) (+ (second r) (fourth r)))
                                                                     (min (second tile) (fourth tile)))
                                                                 (>= (max (first r) (+ (first r) (third r)))
                                                                     (max (first tile) (third tile)))
                                                                 (>= (max (second r) (+ (second r) (fourth r)))
                                                                     (max (second tile) (fourth tile)))))
                                                rectangles)
                                      (setf whole t))
                                    (setf rectangles '()))
                                   ((member operator '("S" "s" "n") :test #'string=) (setf rectangles '()))))
                           data :limit *most-operators*)
          (and whole (not other) (= (length colours) 1) (first colours)))))))

(defun colour-in (pdf revision space operands lookup)
  "The colour OPERANDS give in the colour SPACE (COLOUR-SPACE), as (red green
blue), each 0 to 1; NIL when not known, or for a colorant /None, which
paints nothing. A colorant's tint 0 puts no ink down: white. LOOKUP gives
the page's resources, as for COLOUR-SPACE. Numbers past a thousand either
way are taken as a thousand, as no colour space reaches them."
  (let ((numbers (mapcar (lambda (x) (max -1000 (min 1000 x))) (remove-if-not #'realp operands))))
    (case (first space)
      ((nil :device) (colour-of operands))
      (:separation (destructuring-bind (name alternate function) (rest space)
                     (let ((tint (first numbers)))
                       (cond ((or (null tint) (name-p name "/None")) nil)
                             ((<= tint 0) (list 1 1 1))
                             ((name-p name "/All") (let ((g (- 1 (min 1 tint)))) (list g g g)))
                             (t (let ((out (tint-function-output pdf revision function (list tint))))
                                  (and out (colour-in pdf revision alternate out lookup))))))))
      (:devicen (destructuring-bind (names alternate function) (rest space)
                  (cond ((or (null numbers) (every (lambda (n) (name-p n "/None")) names)) nil)
                        ((every (lambda (n) (<= n 0)) numbers) (list 1 1 1))
                        (t (let ((out (tint-function-output pdf revision function numbers)))
                             (and out (colour-in pdf revision alternate out lookup)))))))
      (:lab (and (= (length numbers) 3) (apply #'lab-colour numbers)))
      (:indexed (destructuring-bind (base highest lookup-table) (rest space)
                  (let* ((index (and (first numbers) (round (first numbers))))
                         (width (case (first base) (:device (second base)) (:lab 3) (t nil)))
                         (octets lookup-table))
                    (when (and (integerp index) width octets (integerp highest) (<= 0 index highest)
                               (<= (* (1+ index) width) (length octets)))
                      ;; each octet spans its component's range: 0 to 1 for a device's, L* 0 to 100 and a*
                      ;; and b* their /Range (-100 to 100 unless given) for Lab
                      (let ((ranges (if (eq (first base) :lab)
                                        (let ((r (third base)))
                                          (list* 0 100 (if (and (= (length r) 4) (every #'realp r))
                                                           r
                                                           '(-100 100 -100 100))))
                                        (loop repeat width append (list 0 1)))))
                        (colour-in pdf revision base
                                   (loop for k from (* index width) below (* (1+ index) width)
                                         for (lo hi) on ranges by #'cddr
                                         collect (+ lo (/ (* (aref octets k) (- hi lo)) 255)))
                                   lookup))))))
      (:pattern (let ((name (find-if #'stringp operands)))
                  (if (and numbers (second space))
                      (colour-in pdf revision (second space) numbers lookup)
                      (and name (pattern-colour pdf revision (funcall lookup "/Pattern" name))))))
      (t nil))))

(defun initial-colour (pdf revision space lookup)
  "The colour SPACE (COLOUR-SPACE) starts at when it is set: black for the
device spaces, every colorant at its full tint, the first entry of an
indexed table; a pattern's none."
  (case (first space)
    ((nil :device) (list 0 0 0))
    (:separation (colour-in pdf revision space (list 1) lookup))
    (:devicen (colour-in pdf revision space (mapcar (constantly 1) (second space)) lookup))
    (:lab (colour-in pdf revision space (list 0 0 0) lookup))
    (:indexed (colour-in pdf revision space (list 0) lookup))
    (t nil)))

(defun box-around (points)
  "The box (x0 y0 x1 y1) around POINTS, each (X . Y)."
  (list (reduce #'min points :key #'car) (reduce #'min points :key #'cdr)
        (reduce #'max points :key #'car) (reduce #'max points :key #'cdr)))

(defun rectangle-p (points)
  "True when POINTS, each (X . Y), are the corners of a rectangle square to
the page, in order round it: two values of x and two of y, give or take a
tenth of a point, each point sharing its x or its y with the next."
  (flet ((distinct (values)
           (let ((found '()))
             (dolist (v values found)
               (unless (find v found :test (lambda (a b) (< (abs (- a b)) 0.1))) (push v found)))))
         (near (a b) (< (abs (- a b)) 0.1)))
    (and (<= 4 (length points) 5)
         (= 2 (length (distinct (mapcar #'car points))))
         (= 2 (length (distinct (mapcar #'cdr points))))
         (loop for (a b) on (append points (list (first points)))
               while b
               always (or (near (car a) (car b)) (near (cdr a) (cdr b)))))))

(defun flatten-curve (x0 y0 x1 y1 x2 y2 x3 y3 emit &optional (depth 0))
  "Call EMIT with the points, after X0 Y0, of straight pieces along the curve
from X0 Y0 by the control points X1 Y1 and X2 Y2 to X3 Y3: halved until its
control points lie within *CURVE-FLATNESS* of the line between its ends, or
halved 12 times."
  (declare (type double-float x0 y0 x1 y1 x2 y2 x3 y3) (type fixnum depth) (type function emit))
  (let* ((dx (- x3 x0)) (dy (- y3 y0)) (length (sqrt (+ (* dx dx) (* dy dy))))
         (far (if (< length 1d-9)
                  (max (sqrt (+ (expt (- x1 x0) 2) (expt (- y1 y0) 2)))
                       (sqrt (+ (expt (- x2 x0) 2) (expt (- y2 y0) 2))))
                  (/ (max (abs (- (* (- x1 x0) dy) (* (- y1 y0) dx))) (abs (- (* (- x2 x0) dy) (* (- y2 y0) dx))))
                     length))))
    (if (or (<= far *curve-flatness*) (>= depth 12))
        (funcall emit x3 y3)
        (let* ((ax (/ (+ x0 x1) 2)) (ay (/ (+ y0 y1) 2))
               (bx (/ (+ x1 x2) 2))
               (by (/ (+ y1 y2) 2))
               (cx (/ (+ x2 x3) 2))
               (cy (/ (+ y2 y3) 2))
               (dx1 (/ (+ ax bx) 2)) (dy1 (/ (+ ay by) 2)) (ex (/ (+ bx cx) 2)) (ey (/ (+ by cy) 2))
               (mx (/ (+ dx1 ex) 2)) (my (/ (+ dy1 ey) 2)))
          (flatten-curve x0 y0 ax ay dx1 dy1 mx my emit (1+ depth))
          (flatten-curve mx my ex ey cx cy x3 y3 emit (1+ depth))))))

(defun outline-of (path starts curves even-odd)
  "The outline a filled shape fills, as (EVEN-ODD . SUBPATHS): SUBPATHS, each
a vector of single-floats x y x y ... on the page, closed from its last point
to its first; EVEN-ODD, true when it is filled by the even-odd rule (f*, B*,
b*), else by the nonzero winding rule. PATH is its points on the page, each
\(X . Y), the last first; STARTS, the places in it (from 0) a subpath begins
at; CURVES, those three points of a curve begin at (its two control points
and its end, from the point before), each cut in straight pieces
\(FLATTEN-CURVE). NIL when it would hold more than *OUTLINE-MOST-FLOATS*
coordinates."
  (let* ((points (coerce (reverse path) 'simple-vector)) (n (length points))
         (starts (sort (copy-list starts) #'<)) (curves (sort (copy-list curves) #'<))
         (subpaths '()) (current (make-array 16 :element-type 'single-float :adjustable t :fill-pointer 0))
         (floats 0))
    (declare (type fixnum floats))
    (labels ((emit (x y)
               (when (> (incf floats 2) *outline-most-floats*)
                 (return-from outline-of nil))
               (vector-push-extend (coerce x 'single-float) current)
               (vector-push-extend (coerce y 'single-float) current))
             (finish ()
               (when (>= (length current) 6)
                 (push (coerce current '(simple-array single-float (*))) subpaths))
               (setf (fill-pointer current) 0)))
      (let ((i 0) (last-x 0d0) (last-y 0d0))
        (declare (type double-float last-x last-y))
        (loop while (< i n)
              do (when (and starts (= (first starts) i))
                   (pop starts)
                   (finish))
                 (loop while (and curves (< (first curves) i)) do (pop curves))
                 (destructuring-bind (x . y) (svref points i)
                   (if (and curves (= (first curves) i) (plusp (length current)) (< (+ i 2) n))
                       (destructuring-bind ((x2 . y2) (x3 . y3)) (list (svref points (1+ i)) (svref points (+ i 2)))
                         (pop curves)
                         (flatten-curve last-x
                                        last-y
                                        (float x 1d0)
                                        (float y 1d0)
                                        (float x2 1d0)
                                        (float y2 1d0)
                                        (float x3 1d0)
                                        (float y3 1d0)
                                        (lambda (px py) (emit px py)))
                         (setf last-x (float x3 1d0) last-y (float y3 1d0))
                         (incf i 3))
                       (progn (emit x y) (setf last-x (float x 1d0) last-y (float y 1d0)) (incf i))))))
      (finish)
      (and subpaths (cons even-odd (nreverse subpaths))))))

(defun box-intersection (a b)
  "Where the boxes A and B overlap, a box (empty when they do not); the other when either is NIL."
  (cond ((null a) b) ((null b) a)
        (t (list (max (first a) (first b)) (max (second a) (second b))
                 (min (third a) (third b)) (min (fourth a) (fourth b))))))

(defun mark-box (mark)
  "MARK's box, as (X0 Y0 X1 Y1)."
  (list (mark-x0 mark) (mark-y0 mark) (mark-x1 mark) (mark-y1 mark)))

(defun inside-box-p (box x y &optional (slack 0.5))
  "True when the point X Y is within BOX, give or take SLACK."
  (and (<= (- (first box) slack) x (+ (third box) slack)) (<= (- (second box) slack) y (+ (fourth box) slack))))

(defun hidden-layers (pdf revision)
  "The object numbers of REVISION's layers (optional content groups) that
are off as it opens, as a list, worked out once for each revision."
  (kept-for-pdf (pdf :hidden-layers revision)
    (let* ((properties (dref pdf revision (catalogue pdf revision) "/OCProperties"))
           (standard (dref pdf revision properties "/D"))
           (all (mapcar #'pdf-ref-p (pdf-array-items (dref pdf revision properties "/OCGs"))))
           (on (mapcar #'pdf-ref-p (pdf-array-items (dref pdf revision standard "/ON"))))
           (off (mapcar #'pdf-ref-p (pdf-array-items (dref pdf revision standard "/OFF")))))
      (remove nil (if (name-p (dref pdf revision standard "/BaseState") "/OFF")
                      (let ((shown (make-hash-table)))
                        (dolist (n on) (setf (gethash n shown) t))
                        (append off (remove-if (lambda (n) (gethash n shown)) all)))
                      off)))))

(defparameter *unsure-zoom-least* 1/10
  "The least magnification a reader may open a file at when the file does
not say which (VIEW-HIDDEN-LAYERS): 10%.")

(defparameter *unsure-zoom-most* 4
  "The most magnification a reader may open a file at when the file does
not say which (VIEW-HIDDEN-LAYERS): 400%.")

(defun view-hidden-layers (pdf revision)
  "The object numbers of REVISION's layers (optional content groups) a
reader that applies /OCProperties /D /AS hides as the file is viewed: those
an /AS entry of /Event /View names, under /Category /View, whose /Usage
/View /ViewState is /OFF, and under /Category /Zoom, whose /Usage /Zoom
/min is above or /max below the magnification the file opens at: its
/OpenAction's /XYZ zoom when it gives one. Opened to fit the window, or
at a zoom it does not say, a reader may show it anywhere between
*UNSURE-ZOOM-LEAST* and *UNSURE-ZOOM-MOST*: only a layer off all through
that is hidden, so that a frame a reader may see is drawn. As a list."
  (let* ((root (catalogue pdf revision))
         (properties (dref pdf revision root "/OCProperties"))
         (standard (dref pdf revision properties "/D"))
         (zooms (let* ((action (dref pdf revision root "/OpenAction"))
                         (items (pdf-array-items (if (pdf-dictionary-p action)
                                                     (dref pdf revision action "/D")
                                                     action)))
                         (zoom (and (name-p (deref pdf revision (second items)) "/XYZ")
                                    (deref pdf revision (fifth items)))))
                    (if (and (realp zoom) (plusp zoom))
                        (cons zoom zoom)
                        (cons *unsure-zoom-least* *unsure-zoom-most*))))
         (off '()))
    (dolist (entry (pdf-array-items (dref pdf revision standard "/AS")) off)
      (let* ((entry (deref pdf revision entry))
             (categories (and (pdf-dictionary-p entry) (name-p (dref pdf revision entry "/Event") "/View")
                              (mapcar (lambda (c) (deref pdf revision c))
                                      (pdf-array-items (dref pdf revision entry "/Category"))))))
        (dolist (group (pdf-array-items (dref pdf revision entry "/OCGs")))
          (let ((number (pdf-ref-p group))
                (usage (dref pdf revision (deref pdf revision group) "/Usage")))
            (when (and number
                       (or (and (some (lambda (c) (name-p c "/View")) categories)
                                (name-p (dref pdf revision (dref pdf revision usage "/View") "/ViewState") "/OFF"))
                           (and (some (lambda (c) (name-p c "/Zoom")) categories)
                                (let* ((zoom (dref pdf revision usage "/Zoom"))
                                       (least (dref pdf revision zoom "/min")) (most (dref pdf revision zoom "/max")))
                                  (or (and (realp least) (> least (cdr zooms)))
                                      (and (realp most) (< most (car zooms))))))))
              (pushnew number off))))))))

(defun layer-off-p (pdf revision hidden value)
  "True when VALUE, an /OC entry or what marked content's /OC names, keeps
what it marks from showing as the file opens: a layer (optional content
group) among HIDDEN, or a membership dictionary (/OCMD) whose layers are
off by its /P: /AllOn when any is off, /AnyOff when none is, /AllOff when
not all are, and /AnyOn, the standard, when all are."
  (let ((number (pdf-ref-p value)))
    (if (and number (member number hidden))
        t
        (let ((dict (deref pdf revision value)))
          (when (and (pdf-dictionary-p dict) (name-p (dref pdf revision dict "/Type") "/OCMD"))
            (let* ((groups (pdf-get dict "/OCGs"))
                   (numbers (remove nil (mapcar #'pdf-ref-p (if (pdf-dictionary-p (deref pdf revision groups))
                                                                (list groups)
                                                                (pdf-array-items (deref pdf revision groups))))))
                   (off (count-if (lambda (n) (member n hidden)) numbers))
                   (policy (dref pdf revision dict "/P")))
              (and numbers
                   (cond ((name-p policy "/AllOn") (plusp off))
                         ((name-p policy "/AnyOff") (zerop off))
                         ((name-p policy "/AllOff") (< off (length numbers)))
                         (t (= off (length numbers)))))))))))

(defun note-all-operators (pdf)
  "Note in PDF that its pages were read no further, *MOST-OPERATORS-IN-ALL* followed."
  (note pdf
        "Its pages draw more than ~:d operators in all, every save's pages together (*most-operators-in-all*): ~
         the pages after were not read"
        *most-operators-in-all*))

(defun joined-content (pieces length)
  "PIECES, a list of octet vectors, joined in one vector of LENGTH octets, a
line end after each."
  (let ((joined (make-array length :element-type '(unsigned-byte 8) :initial-element 10)) (at 0))
    (dolist (piece pieces joined)
      (replace joined piece :start1 at)
      (incf at (1+ (length piece))))))

;;; How a content stream's strings are spelled

(defun short-escape (octet)
  "The letter qpdf writes after a backslash for OCTET in a literal string
\(n r t b f for the line feed, return, tab, backspace and form feed, the
bracket or backslash itself), or NIL when it writes OCTET another way."
  (case octet (10 110) (13 114) (9 116) (8 98) (12 102) ((40 41 92) octet)))

(defun string-spelling-class (string)
  "How qpdf spells STRING, the octets of a string shown, when it writes a
content stream anew: 2 in hex, 3 in hex with a digit that is a letter, 0 as
a literal of its octets as they are, 1 as a literal with an escape. It
writes hex when an octet is under 24 and none of line feed, return, tab,
backspace and form feed, or when more than a fifth of the octets are not
printable ASCII (32 to 126) nor one of those five. O(length), nothing made."
  (let ((low nil) (other 0) (letter nil) (escape nil))
    (loop for octet across string
          do (cond ((or (<= 32 octet 126) (member octet '(10 13 9 8 12)))
                    (when (or (short-escape octet) (< octet 32)) (setf escape t)))
                   (t (incf other)
                      (when (< octet 24) (setf low t))
                      (when (< octet 160) (setf escape t))))
             (when (or (>= (ash octet -4) 10) (>= (logand octet 15) 10)) (setf letter t)))
    (cond ((or low (> other (floor (length string) 5))) (if letter 3 2))
          (escape 1)
          (t 0))))

(defun spelled-anew-end (data at string)
  "Where the spelling of STRING ends in the content stream DATA when it is
written from AT as qpdf writes a string of a content stream it writes anew
\(STRING-SPELLING-CLASS): in hex, its digits' letters small, or as a literal
with \\n \\r \\t \\b \\f, a backslash before a bracket or a backslash, three
octal digits for an octet under 32, 127 to 159, and every other octet as it
is. NIL when it is written another way. O(length), nothing made."
  (let ((n (length data)) (i at))
    (flet ((next-is (octet) (and (< i n) (= (aref data i) octet) (incf i))))
      (if (>= (string-spelling-class string) 2)
          (and (next-is 60)
               (loop for octet across string
                     always (and (next-is (char-code (char-downcase (digit-char (ash octet -4) 16))))
                                 (next-is (char-code (char-downcase (digit-char (logand octet 15) 16))))))
               (next-is 62)
               i)
          (and (next-is 40)
               (loop for octet across string
                     always (let ((letter (short-escape octet)))
                              (cond (letter (and (next-is 92) (next-is letter)))
                                    ((or (<= 32 octet 126) (>= octet 160)) (next-is octet))
                                    (t (and (next-is 92)
                                            (next-is (+ 48 (ash octet -6)))
                                            (next-is (+ 48 (logand (ash octet -3) 7)))
                                            (next-is (+ 48 (logand octet 7))))))))
               (next-is 41)
               i)))))

(defun count-spellings (counts data operands from end)
  "Count into COUNTS, a vector of eight, how the strings among OPERANDS of a
text-showing operator are spelled in the content stream DATA between FROM
and END: for each class of STRING-SPELLING-CLASS, at twice its number those
spelled as qpdf spells a string it writes anew (SPELLED-ANEW-END), one
after it those spelled another way. An empty string is not counted. Past the
first spelled another way, or a place where no string begins, the rest of
the operator is not counted. O(octets of the operator), nothing made."
  (let ((i from))
    (labels ((skip (numbers)
               (loop while (and (< i end)
                                (let ((c (aref data i)))
                                  (or (pdf-white-p c) (= c 91) (= c 93)
                                      (and numbers (or (<= 48 c 57) (member c '(43 45 46)))))))
                     do (incf i)))
             (count-one (operand)
               ;; true while the walk can go on
               (cond ((numberp operand) (skip t) t)
                     ((and (vectorp operand) (not (stringp operand)))
                      (skip t)
                      (and (< i end) (member (aref data i) '(40 60))
                           (if (zerop (length operand))
                               ;; () or <>, passed over; one written longer ends the walk
                               (and (< (1+ i) end) (= (aref data (1+ i)) (if (= (aref data i) 40) 41 62)) (incf i 2))
                               (let ((class (string-spelling-class operand)) (after (spelled-anew-end data i operand)))
                                 (incf (aref counts (+ (* 2 class) (if after 0 1))))
                                 (and after (setf i after))))))
                     ((listp operand) (every #'count-one operand))
                     (t nil))))
      (every #'count-one operands))))

(defstruct (page-drawing (:constructor make-page-drawing (pdf revision page most left hidden)) (:copier nil)
                         (:predicate nil))
  "What PAGE-MARKS keeps while it reads PAGE of REVISION of PDF: the MARKS so
far, in the order drawn, the STROKES (outlines drawn and not filled, as
marks of kind :stroke kept apart from the MARKS), the PROBLEMS met, the latest first, how many marks
\(ORDER) and OPERATORS so far, the MOST operators the page may draw and
those LEFT of all pages' (*MOST-OPERATORS-IN-ALL*), the HIDDEN layers, and
each resources dictionary's tables by kind (RESOURCE-TABLES), and how the
strings its own content streams show are spelled (SPELLINGS, as
COUNT-SPELLINGS counts them)."
  pdf revision page most left hidden
  (marks (make-array 0 :adjustable t :fill-pointer 0)) (strokes (make-array 0 :adjustable t :fill-pointer 0))
  (problems '()) (order 0) (operators 0)
  (resource-tables (make-hash-table :test 'eq))
  (spellings (make-array 8 :initial-element 0)))

(defstruct (content-reading (:constructor make-content-reading
                                (drawing resources state stream source depth segments))
                            (:copier nil) (:predicate nil))
  "One content stream being read into DRAWING (PAGE-DRAWING): its RESOURCES, the
graphics STATE and the STACK of those saved, the STREAM index and the SOURCE
object drawing, how deep in forms (DEPTH), and for a page's content streams
joined, SEGMENTS, a vector of (START END NUMBER INDEX) of the data, in order. TM
and TLM, the text matrices; PATH, the points of the path being built on the
page, the last first, PATH-FROM where its operators begin, POINTS how many,
STARTS and CURVES the places subpaths and curves begin; ANCHOR, where the
operators placing the current text begin; CLIP-NEXT, true or :even-odd when the
path clips once painted; TAGS, the marked content open, innermost first, each
\(TAG HIDDEN ACTUAL MCID) with what it inherits from the tags outside it: HIDDEN
true when any is in a layer that is off, ACTUAL and MCID the innermost given;
DEPTH-PAST, how many q and BMC or BDC opened past 256 deep, counted, not kept
\(each a list of two counts); BLOCKS, how many q blocks began at the top; STOPS,
scratch for where characters begin and end, NUDGES for how far the text is moved
on after each."
  drawing resources state stream source depth segments
  (stack '()) (tm (list 1 0 0 1 0 0)) (tlm (list 1 0 0 1 0 0))
  (path '()) (path-from nil) (points 0) (starts '()) (curves '()) (anchor nil) (clip-next nil) (tags '()) (blocks 0)
  (stack-depth 0) (tag-depth 0) (depth-past (list 0 0))
  (stops (make-array 64 :element-type 'double-float :adjustable t :fill-pointer 0))
  (nudges (make-array 64 :element-type 'single-float :adjustable t :fill-pointer 0)))

(defun content-resource (reading kind name)
  "The value named NAME among the resources of KIND (\"/Font\", \"/XObject\")
READING draws with; each kind made a table once, as a page may name them
many times over."
  (let* ((drawing (content-reading-drawing reading)) (resources (content-reading-resources reading))
         (tables (page-drawing-resource-tables drawing))
         (kinds (or (gethash resources tables) (setf (gethash resources tables) (make-hash-table :test 'equal))))
         (names (or (gethash kind kinds)
                    (setf (gethash kind kinds)
                          (let ((group (dref (page-drawing-pdf drawing) (page-drawing-revision drawing) resources kind))
                                (table (make-hash-table :test 'equal)))
                            (when (pdf-dictionary-p group)
                              (loop for (key . value) in (reverse group) do (setf (gethash key table) value)))
                            table)))))
    (values (gethash name names))))

(defun content-resource-function (reading)
  "A function of a kind and a name giving that resource of READING
\(CONTENT-RESOURCE), for the colour readers; of :HOLDERS, the numbers of
the objects READING's resources may be written in (READING-HOLDERS)."
  (lambda (kind name)
    (if (eq kind :holders) (reading-holders reading) (content-resource reading kind name))))

(defun reading-holders (reading)
  "The numbers of the objects what READING draws with may be written in: the
form drawing it, its page and the page-tree nodes above, and the objects
their resources and colour spaces are kept in."
  (let* ((drawing (content-reading-drawing reading)) (page (page-drawing-page drawing))
         (pdf (page-drawing-pdf drawing)) (revision (page-drawing-revision drawing))
         (source (content-reading-source reading))
         (form (and (integerp source) (deref pdf revision (list :ref source 0))))
         (nodes (cons (page-number page) (page-ancestors page))))
    (remove-duplicates
     (remove nil (append (list (and (integerp source) source)
                               (pdf-ref-p (pdf-get (content-reading-resources reading) "/ColorSpace"))
                               (pdf-ref-p (pdf-get form "/Resources")))
                         nodes
                         (mapcar (lambda (n) (pdf-ref-p (pdf-get (deref pdf revision (list :ref n 0)) "/Resources")))
                                 (remove nil nodes)))))))

(defun content-segment (reading at)
  "The segment of READING's joined content streams (START END NUMBER INDEX)
that the octet AT is in: the last starting at or before it, else the
first; NIL when READING is not of joined streams."
  (let ((segments (content-reading-segments reading)))
    (when segments
      (aref segments (max 0 (1- (bisect (middle 0 (length segments)) (<= (first (aref segments middle)) at))))))))

(defun content-stream-at (reading at)
  "The index of the content stream the octet AT of READING is in."
  (let ((s (content-segment reading at))) (if s (fourth s) (content-reading-stream reading))))

(defun content-place (reading at)
  "Where the octet AT of what READING reads is kept: (NUMBER . PLACE), the
object number of the stream and the place in its decoded octets."
  (let ((s (content-segment reading at)))
    (if s (cons (third s) (- (min at (second s)) (first s))) (cons (content-reading-source reading) at))))

(defun add-mark (reading mark from to &optional colour-at stroke)
  "Add MARK, drawn by READING's operators FROM to TO, to its drawing, with
where it is drawn from, the marked content it is in, and COLOUR-AT, the
stream and the place of the operator setting its colour (SOURCE FROM . TO).
When STROKE, MARK is an outline drawn and not filled: it goes among the
drawing's strokes, ordered half a step after the mark drawn before it."
  (let* ((drawing (content-reading-drawing reading)) (source (content-reading-source reading))
         (tag (first (content-reading-tags reading))) (s (content-segment reading from)))
    (setf (mark-order mark) (if stroke (+ (page-drawing-order drawing) 1/2) (incf (page-drawing-order drawing)))
          (mark-stream mark) (if s (fourth s) (content-reading-stream reading))
          (mark-source mark) (if s (third s) source)
          (mark-from mark) (if s (- from (first s)) from)
          (mark-to mark) (if s (- (min to (second s)) (first s)) to)
          (mark-colour-at mark) (and colour-at (eql (first colour-at) source)
                                     (let ((c (content-segment reading (cadr colour-at))))
                                       (cond ((null c) (rest colour-at))
                                             ((eq c s) (cons (- (cadr colour-at) (first c))
                                                             (- (min (cddr colour-at) (second c)) (first c)))))))
          (mark-hidden mark) (and (second tag) t)
          (mark-mcid mark) (fourth tag)
          (mark-block mark) (and (content-reading-stack reading) (content-reading-blocks reading)))
    (when (third tag) (setf (mark-actual mark) (third tag)))
    (vector-push-extend mark (if stroke (page-drawing-strokes drawing) (page-drawing-marks drawing)))))

(defun path-point (reading x y)
  "Add the point X Y, in the units of READING's CTM, to the path it builds."
  (multiple-value-bind (px py) (apply-matrix (state-ctm (content-reading-state reading)) x y)
    (push (cons px py) (content-reading-path reading)))
  (incf (content-reading-points reading)))

(defun note-unread (reading control &rest arguments)
  "Note among the problems of the page READING draws that something of it was
not read: CONTROL, a format string, and its ARGUMENTS, after the page's
number; said once however often it is met."
  (let ((drawing (content-reading-drawing reading)))
    (pushnew (format nil "page ~d ~?" (1+ (page-index (page-drawing-page drawing))) control arguments)
             (page-drawing-problems drawing) :test #'string=)))

(defun unseen-by-clip-p (frame clip)
  "True when text of FRAME (MARK-FRAME) lies wholly outside CLIP, the box
clipped to, so that none of its ink is drawn: from a fifth of its height under
its baseline, where its tails end, to three quarters of it above, where its
capitals do. NIL for text that shows in part, and where CLIP is NIL."
  (and clip
       (let ((shown (box-intersection (frame-box frame 0 1 -0.2 0.75) clip)))
         (or (>= (first shown) (third shown)) (>= (second shown) (fourth shown))))))

(defun text-mark (reading words start pos shows singles wide)
  "A mark of the text WORDS READING shows from START (X Y MATRIX), POS
points along its baseline, in SHOWS strings of which SINGLES show one
character each, with WIDE moves between words: its box and frame on the
page, where each character begins and ends and how far the text was moved
on after each (NUDGES), its font, size and colour."
  (let ((state (content-reading-state reading)) (stops (content-reading-stops reading)))
    (destructuring-bind (x y m) start
      (multiple-value-bind (x1 y1)
          (apply-matrix (matrix-times (content-reading-tm reading) (state-ctm state)) 0 (state-rise state))
        (let* ((size (state-size state)) (scale (state-scale state))
               (up (sqrt (+ (expt (third m) 2) (expt (fourth m) 2))))
               (across (sqrt (+ (expt (first m) 2) (expt (second m) 2))))
               ;; a size below 0 turns the characters over, which the frame keeps: they are as tall
               (height (abs (* size up)))
               (frame (make-array 6 :element-type 'double-float))
               (mode (state-mode state)))
          (setf (aref frame 0) (float x 1d0) (aref frame 1) (float y 1d0)
                (aref frame 2) (float (- x1 x) 1d0) (aref frame 3) (float (- y1 y) 1d0)
                (aref frame 4) (float (* size (third m)) 1d0) (aref frame 5) (float (* size (fourth m)) 1d0))
          (make-mark :kind :text :text words :x0 (min x x1) :y0 (min y y1) :x1 (max x x1) :frame frame
                     :nudges (let ((nudges (content-reading-nudges reading)))
                               (and (= (length nudges) (length words)) (find 0f0 nudges :test-not #'=)
                                    (copy-seq nudges)))
                     :stops (and (/= pos 0) (= (length stops) (* 2 (length words)))
                                 (let ((v (make-array (length stops) :element-type 'single-float)))
                                   (dotimes (k (length stops) v)
                                     (setf (aref v k) (coerce (/ (aref stops k) pos) 'single-float)))))
                     :y1 (+ (max y y1) height) :font (state-font state) :size height :mode mode
                     :colour (case mode ((0 2 4 6) (state-fill state)) ((1 5) (state-stroke state)))
                     :alpha (state-alpha state)
                     :clipped (unseen-by-clip-p frame (state-clip state))
                     :shows (max 1 shows) :singles singles :wide wide
                     :squeeze (if (plusp up) (* scale (/ across up)) 1)
                     :spacing (if (/= size 0) (/ (state-character-spacing state) size) 0)))))))

(defun show-text (reading items from to)
  "Show ITEMS, strings as octets and spacings as numbers, drawn by READING's
operators FROM to TO: the text matrix moved on past them, and a mark of
their text added (TEXT-MARK) when the font is known and shows any."
  (with-accessors ((tm content-reading-tm) (state content-reading-state) (stops content-reading-stops)
                   (nudges content-reading-nudges))
      reading
    (let* ((font (state-font state)) (size (state-size state)) (scale (state-scale state))
           (text (make-string-output-stream)) (start nil) (shows 0) (singles 0) (wide 0) (pos 0)
           (misnamed (and font (font-misnamed font)))
           (drawn (and misnamed (make-string-output-stream))))
      ;; where each character begins and ends along the baseline, from where the first begins
      (setf (fill-pointer stops) 0 (fill-pointer nudges) 0)
      (when font
        (dolist (item items)
          (cond ((realp item)
                 (let ((nudge (coerce (max -1000000 (min 1000000 (- item))) 'single-float)))
                   ;; a move right of more than a fifth of the size: a space between words
                   (cond ((and start (> (/ (- item) 1000) 0.2))
                          (incf wide)
                          (write-char #\Space text)
                          (when drawn (write-char #\Space drawn))
                          (vector-push-extend (float pos 1d0) stops)
                          (vector-push-extend (float pos 1d0) stops)
                          (vector-push-extend nudge nudges))
                         ((plusp (fill-pointer nudges))
                          (incf (aref nudges (1- (fill-pointer nudges))) nudge))))
                 (when start (incf pos (* (/ (- item) 1000) size scale)))
                 (setf tm (translated tm (* (/ (- item) 1000) size scale) 0)))
                ((typep item 'octets)
                 (when (>= (length item) *longest-shown-string*)
                   (note-unread reading "shows a string of more than ~:d octets: the rest of it was not read"
                                *longest-shown-string*))
                 (let ((codes (font-codes font item)))
                   (incf shows)
                   (when (= (length codes) 1) (incf singles))
                   (dolist (code codes)
                     (unless start
                       (let ((m (matrix-times tm (state-ctm state))))
                         (multiple-value-bind (x y) (apply-matrix m 0 (state-rise state)) (setf start (list x y m)))))
                     (write-string (cdr code) text)
                     (when drawn
                       (let ((wrong (assoc (car code) misnamed)))
                         (if wrong (write-char (second wrong) drawn) (write-string (cdr code) drawn))))
                     (let* ((width (* (font-scale font)
                                      (or (gethash (car code) (font-widths font)) (font-default-width font))))
                            (glyph (* (/ width 1000) size scale))
                            (count (max 1 (length (cdr code))))
                            (advance (* (+ (* (/ width 1000) size) (state-character-spacing state)
                                           (if (and (= (car code) 32) (not (font-two-octet font)))
                                               (state-word-spacing state)
                                               0))
                                        scale)))
                       (dotimes (k (length (cdr code)))
                         (vector-push-extend 0f0 nudges)
                         (vector-push-extend (float (+ pos (/ (* glyph k) count)) 1d0) stops)
                         (vector-push-extend (float (+ pos (/ (* glyph (1+ k)) count)) 1d0) stops))
                       (incf pos advance)
                       (setf tm (translated tm advance 0)))))))))
      (let ((words (get-output-stream-string text)))
        (when (and start (plusp (length words)))
          (add-mark reading (let ((m (text-mark reading words start pos shows singles wide)))
                              (when drawn
                                (let ((seen (get-output-stream-string drawn)))
                                  (unless (string= seen words) (setf (mark-drawn m) seen))))
                              (setf (mark-shown m) (cons (content-place reading from) (content-place reading to)))
                              m)
                    (min from (or (content-reading-anchor reading) from)) to
                    (case (state-mode state) ((1 5) (state-stroke-at state)) (t (state-fill-at state)))))))))

(defun opaque-p (state)
  "True when what STATE paints hides what is beneath: 0.9 opaque or more,
with no blend mode or soft mask."
  (and (>= (state-alpha state) 0.9) (not (state-blended state)) (not (state-masked state))))

(defun paint-path (reading fill to &optional even-odd stroked)
  "End the path READING builds, drawn by its operators to TO: when FILL, a
filled shape of it added, by the even-odd rule when EVEN-ODD, outlined too
when STROKED; when STROKED alone, an opaque outline added among the
drawing's strokes, a mark of kind :stroke whose box takes in half the
line's width; and when a clip waits, what is drawn after clipped to it."
  (with-accessors ((path content-reading-path) (state content-reading-state)
                   (starts content-reading-starts) (curves content-reading-curves)
                   (clip-next content-reading-clip-next))
      reading
    (when (and fill path)
      ;; what shows of it: its box within what is clipped to
      (let ((box (box-intersection (box-around path) (state-clip state))))
        (when (and (< (first box) (third box)) (< (second box) (fourth box)))
          (add-mark reading
                    (make-mark :kind :fill :x0 (first box) :y0 (second box) :x1 (third box) :y1 (fourth box)
                               :colour (state-fill state) :alpha (state-alpha state)
                               :text (and (rectangle-p path) "rectangle")
                               :outline (and (opaque-p state) (outline-of path starts curves even-odd))
                               :clips (state-clips state)
                               :stroke (and stroked (state-stroke state))
                               :stroke-alpha (state-stroke-alpha state)
                               :stroke-width (and stroked
                                                  (destructuring-bind (a b c d e f) (state-ctm state)
                                                    (declare (ignore e f))
                                                    (* (state-line-width state) (sqrt (abs (- (* a d) (* b c))))))))
                    (or (content-reading-path-from reading) to) to (state-fill-at state)))))
    (when (and stroked (not fill) path (>= (state-stroke-alpha state) 0.9) (not (state-blended state))
               (not (state-masked state)))
      (let* ((width (destructuring-bind (a b c d e f) (state-ctm state)
                      (declare (ignore e f))
                      (* (state-line-width state) (sqrt (abs (- (* a d) (* b c)))))))
             (around (box-around path))
             (box (box-intersection (list (- (first around) (/ width 2)) (- (second around) (/ width 2))
                                          (+ (third around) (/ width 2)) (+ (fourth around) (/ width 2)))
                                    (state-clip state))))
        (when (and (< (first box) (third box)) (< (second box) (fourth box)))
          (add-mark reading
                    (make-mark :kind :stroke :x0 (first box) :y0 (second box) :x1 (third box) :y1 (fourth box)
                               :colour (state-stroke state) :alpha (state-stroke-alpha state)
                               :text (and (rectangle-p path) "rectangle") :clips (state-clips state)
                               :stroke (state-stroke state) :stroke-alpha (state-stroke-alpha state)
                               :stroke-width width)
                    (or (content-reading-path-from reading) to) to nil t))))
    (when (and clip-next path)
      (setf (state-clip state) (box-intersection (state-clip state) (box-around path)))
      (let ((outline (outline-of path starts curves (eq clip-next :even-odd))))
        (when outline (push outline (state-clips state)))))
    (setf path '() (content-reading-path-from reading) nil clip-next nil (content-reading-points reading) 0
          starts '() curves '())))

(defun place-picture (reading name object dict from to)
  "Add a mark of the picture NAME, the object numbered OBJECT (NIL for one
inline) with the dictionary DICT, drawn by READING's operators FROM to TO
in the unit square of its CTM."
  (let* ((state (content-reading-state reading))
         (ctm (state-ctm state))
         (clip (state-clip state))
         (box (box-around (loop for (x y) in '((0 0) (1 0) (0 1) (1 1))
                                collect (multiple-value-bind (px py) (apply-matrix ctm x y) (cons px py))))))
    (add-mark reading (make-mark :kind :image :text name :x0 (first box) :y0 (second box) :x1 (third box)
                                 :y1 (fourth box) :object object :dict (and (pdf-dictionary-p dict) dict)
                                 :alpha (state-alpha state)
                                 ;; a picture reaching past what it is clipped to shows only in part, or not at all
                                 :clipped (and clip (not (and (inside-box-p clip (first box) (second box))
                                                              (inside-box-p clip (third box) (fourth box))))
                                               (let ((shown (box-intersection clip box)))
                                                 (if (and (< (first shown) (third shown))
                                                          (< (second shown) (fourth shown)))
                                                     t
                                                     :whole)))
                                 :matrix (subseq ctm 0 4))
              from to)))

(defun operand-number (operands k)
  "The Kth of OPERANDS, from 0, bounded (COORDINATE-BOUNDED) when it is a number, else 0."
  (let ((v (nth k operands))) (if (realp v) (coordinate-bounded v) 0)))

(defun graphics-state-operator (reading name)
  "Take into READING's graphics state the graphics state parameters named
NAME among its resources (gs): opacity, line width, blend mode, soft mask."
  (let* ((drawing (content-reading-drawing reading)) (state (content-reading-state reading))
         (pdf (page-drawing-pdf drawing)) (revision (page-drawing-revision drawing))
         (gs (deref pdf revision (content-resource reading "/ExtGState" name)))
         (alpha (dref pdf revision gs "/ca"))
         (stroke-alpha (dref pdf revision gs "/CA"))
         (width (dref pdf revision gs "/LW"))
         (blend (let ((b (dref pdf revision gs "/BM")))
                  (if (consp b) (deref pdf revision (first (pdf-array-items b))) b)))
         (mask (dref pdf revision gs "/SMask")))
    (when (realp alpha) (setf (state-alpha state) alpha))
    (when (realp stroke-alpha) (setf (state-stroke-alpha state) stroke-alpha))
    (when (realp width) (setf (state-line-width state) width))
    (when blend
      (setf (state-blended state) (not (or (name-p blend "/Normal") (name-p blend "/Compatible")))))
    (when mask
      (setf (state-masked state) (not (name-p mask "/None"))))))

(defun state-operator (reading key operands from end)
  "Follow the operator KEY, a keyword, with OPERANDS, written FROM to END in
READING's content, when it saves, restores or changes the graphics state:
q Q cm w gs and the colour operators."
  (with-accessors ((state content-reading-state) (stack content-reading-stack)) reading
    (let* ((drawing (content-reading-drawing reading))
           (pdf (page-drawing-pdf drawing)) (revision (page-drawing-revision drawing)))
      (flet ((at () (list* (content-reading-source reading) from end)))
        (case key
          (:|q| (unless stack (incf (content-reading-blocks reading)))
           ;; past 256 deep a q is counted, not kept: its Q restores nothing
           (if (>= (content-reading-stack-depth reading) 256)
               (incf (first (content-reading-depth-past reading)))
               (progn (incf (content-reading-stack-depth reading))
                      (push (copy-state state) stack))))
          (:|Q| (cond ((plusp (first (content-reading-depth-past reading)))
                       (decf (first (content-reading-depth-past reading))))
                      (stack (decf (content-reading-stack-depth reading))
                             (setf state (pop stack)))))
          (:|cm| (when (and (= (length operands) 6) (every #'realp operands))
                   (setf (state-ctm state) (matrix-times operands (state-ctm state)))))
          (:|w| (when (realp (first operands)) (setf (state-line-width state) (operand-number operands 0))))
          (:|gs| (graphics-state-operator reading (first operands)))
          ((:|g| :|rg| :|k|)
           (setf (state-fill state) (colour-of operands) (state-fill-space state) nil (state-fill-at state) (at)))
          ((:|G| :|RG| :|K|)
           (setf (state-stroke state) (colour-of operands) (state-stroke-space state) nil (state-stroke-at state) (at)))
          ((:|sc| :|scn|)
           (setf (state-fill state) (colour-in pdf revision (state-fill-space state) operands
                                               (content-resource-function reading))
                 (state-fill-at state) (at)))
          ((:|SC| :|SCN|)
           (setf (state-stroke state) (colour-in pdf revision (state-stroke-space state) operands
                                                 (content-resource-function reading))
                 (state-stroke-at state) (at)))
          (:|cs| (let ((space (colour-space pdf revision (first operands) (content-resource-function reading))))
                   (setf (state-fill-space state) space
                         (state-fill state) (initial-colour pdf revision space (content-resource-function reading))
                         (state-fill-at state) (at))))
          (:|CS| (let ((space (colour-space pdf revision (first operands) (content-resource-function reading))))
                   (setf (state-stroke-space state) space
                         (state-stroke state) (initial-colour pdf revision space (content-resource-function reading))
                         (state-stroke-at state) (at)))))))))

(defun path-operator (reading key operands end)
  "Follow the operator KEY, a keyword, with OPERANDS, ending at END in
READING's content, when it builds, clips to or paints a path."
  (flet ((n (k) (operand-number operands k))
         (point (x y) (path-point reading x y))
         (subpath () (push (content-reading-points reading) (content-reading-starts reading)))
         (curve () (push (content-reading-points reading) (content-reading-curves reading))))
    (case key
      (:|m| (subpath) (point (n 0) (n 1)))
      (:|l| (point (n 0) (n 1)))
      (:|c| (curve) (point (n 0) (n 1)) (point (n 2) (n 3)) (point (n 4) (n 5)))
      (:|v| (let ((path (content-reading-path reading)))
              ;; the current point once more, as the first control point
              (if path
                  (progn (curve) (push (first path) (content-reading-path reading))
                    (incf (content-reading-points reading)))
                  (point (n 0) (n 1))))
       (point (n 0) (n 1)) (point (n 2) (n 3)))
      (:|y| (curve) (point (n 0) (n 1)) (point (n 2) (n 3)) (point (n 2) (n 3)))
      (:|re| (let ((x (n 0)) (y (n 1)) (w (n 2)) (h (n 3)))
               (subpath) (point x y) (point (+ x w) y) (point (+ x w) (+ y h)) (point x (+ y h))))
      (:|W| (setf (content-reading-clip-next reading) t))
      (:|W*| (setf (content-reading-clip-next reading) :even-odd))
      ((:|f| :|F|) (paint-path reading t end))
      (:|f*| (paint-path reading t end t))
      ((:|B| :|b|) (paint-path reading t end nil t))
      ((:|B*| :|b*|) (paint-path reading t end t t))
      ((:|S| :|s|) (paint-path reading nil end nil t))
      (:|n| (paint-path reading nil end)))))

(defun text-operator (reading key operands from end)
  "Follow the operator KEY, a keyword, with OPERANDS, written FROM to END in
READING's content, when it sets the text state, moves the text or shows it."
  (with-accessors ((state content-reading-state) (tm content-reading-tm) (tlm content-reading-tlm)) reading
    (flet ((n (k) (operand-number operands k))
           (next-line () (setf tlm (translated tlm 0 (- (state-leading state))) tm tlm))
           (strings () (remove-if-not (lambda (o) (typep o 'octets)) operands)))
      (case key
        (:|BT| (setf tm (list 1 0 0 1 0 0) tlm (list 1 0 0 1 0 0)))
        (:|Tf| (let ((value (content-resource reading "/Font" (first operands)))
                     (drawing (content-reading-drawing reading)))
                 (setf (state-font state) (and value (font-of (page-drawing-pdf drawing)
                                                              (page-drawing-revision drawing) value))
                       (state-size state) (n 1))))
        (:|Tc| (setf (state-character-spacing state) (n 0)))
        (:|Tw| (setf (state-word-spacing state) (n 0)))
        (:|Tz| (setf (state-scale state) (/ (n 0) 100)))
        (:|TL| (setf (state-leading state) (n 0)))
        (:|Tr| (setf (state-mode state) (let ((m (first operands))) (if (and (integerp m) (<= 0 m 7)) m 0))))
        (:|Ts| (setf (state-rise state) (n 0)))
        (:|Td| (setf tlm (translated tlm (n 0) (n 1)) tm tlm))
        (:|TD| (setf (state-leading state) (- (n 1)) tlm (translated tlm (n 0) (n 1)) tm tlm))
        (:|Tm| (when (matrix-p operands) (setf tlm operands tm operands)))
        (:|T*| (next-line))
        (:|Tj| (show-text reading (strings) from end))
        (:|'| (next-line) (show-text reading (strings) from end))
        (:|"| (setf (state-word-spacing state) (n 0) (state-character-spacing state) (n 1))
         (next-line)
         (show-text reading (strings) from end))
        (:|TJ| (show-text reading (let ((items (first operands))) (and (listp items) items)) from end))))))

(defun tag-operator (reading key operands)
  "Follow the operator KEY, a keyword, with OPERANDS in READING's content,
when it opens or closes marked content: noting whether it is in a layer
that is off, the text it stands for, and its marked content identifier
\(MCID), each inherited from the tags outside it. Past 256 deep a tag is
counted, not kept."
  (flet ((open-tag (tag hidden actual mcid)
           (let ((outer (first (content-reading-tags reading))))
             (if (>= (content-reading-tag-depth reading) 256)
                 (incf (second (content-reading-depth-past reading)))
                 (progn (incf (content-reading-tag-depth reading))
                        (push (list tag (or hidden (second outer)) (or actual (third outer)) (or mcid (fourth outer)))
                              (content-reading-tags reading)))))))
    (case key
      (:|BMC| (open-tag (first operands) nil nil nil))
      (:|BDC| (let* ((drawing (content-reading-drawing reading))
                     (named (let ((p (second operands))) (if (stringp p) (content-resource reading "/Properties" p) p)))
                     (pdf (page-drawing-pdf drawing)) (revision (page-drawing-revision drawing))
                     (properties (deref pdf revision named))
                     (actual (or (dref pdf revision properties "/ActualText") (dref pdf revision properties "/Alt"))))
                (open-tag (first operands)
                          (and (name-p (first operands) "/OC")
                               (layer-off-p pdf revision (page-drawing-hidden drawing) named))
                          (and (stringp actual) actual)
                          (let ((mcid (dref pdf revision properties "/MCID"))) (and (integerp mcid) mcid)))))
      (:|EMC| (cond ((plusp (second (content-reading-depth-past reading)))
                     (decf (second (content-reading-depth-past reading))))
                    ((plusp (content-reading-tag-depth reading))
                     (decf (content-reading-tag-depth reading))
                     (pop (content-reading-tags reading))))))))

(defparameter *shading-text* "shading"
  "The text a mark painted by a shading carries (SHADING-MARK), told by SHADING-MARK-P.")

(defun shading-mark-p (mark)
  "True when MARK is a fill painted by a shading (SHADING-MARK), whose colour
may change across it."
  (and (eq (mark-kind mark) :fill) (equal (mark-text mark) *shading-text*)))

(defun shading-mark (reading name from end)
  "Add a mark of what the shading NAME paints, drawn by READING's operators
FROM to END: a filled shape where it reaches within what is clipped to
\(the page when nothing is), of a colour known or not."
  (let* ((drawing (content-reading-drawing reading)) (state (content-reading-state reading))
         (pdf (page-drawing-pdf drawing)) (revision (page-drawing-revision drawing))
         (box (or (state-clip state) (page-media (page-drawing-page drawing))))
         (shading (content-resource reading "/Shading" name))
         (region (and box (< (first box) (third box)) (< (second box) (fourth box))
                      (shading-region pdf revision shading (state-ctm state) box (state-clips state)))))
    (when region
      (add-mark reading
                (make-mark :kind :fill :text *shading-text*
                           :x0 (reduce #'min region :key #'car) :y0 (reduce #'min region :key #'cdr)
                           :x1 (reduce #'max region :key #'car) :y1 (reduce #'max region :key #'cdr)
                           :colour (shading-colour pdf revision shading (content-resource-function reading))
                           :alpha (state-alpha state) :clips (state-clips state)
                           :outline (and (opaque-p state)
                                         (list nil (let ((v (make-array (* 2 (length region))
                                                                        :element-type 'single-float)))
                                                     (loop for (x . y) in region for k from 0 by 2
                                                           do (setf (aref v k) (coerce x 'single-float)
                                                                    (aref v (1+ k)) (coerce y 'single-float)))
                                                     v))))
                from end nil))))

(defun object-operator (reading key operands from end)
  "Follow the operator KEY, a keyword, with OPERANDS, written FROM to END in
READING's content, when it draws a picture, a shading or a form. A form's
own content is read in its turn, no deeper than *DEEPEST-FORM*, within the
marked content around it and clipped to its /BBox; one deeper, or whose
content cannot be decoded, is noted (NOTE-UNREAD). A picture or a form whose
/OC keeps it from showing (LAYER-OFF-P) is drawn as in a layer that is off."
  (case key
    (:|BI| (place-picture reading "(inline)" nil (first operands) from end))
    (:|sh| (shading-mark reading (first operands) from end))
    (:|Do| (let* ((drawing (content-reading-drawing reading))
                  (pdf (page-drawing-pdf drawing)) (revision (page-drawing-revision drawing))
                  (number (pdf-ref-p (content-resource reading "/XObject" (first operands))))
                  (object (and number (revision-object pdf revision number)))
                  (dict (and object (pdf-indirect-get object :value)))
                  (subtype (dref pdf revision dict "/Subtype"))
                  (outer (content-reading-tags reading))
                  (tags (if (and (pdf-get dict "/OC")
                                 (layer-off-p pdf revision (page-drawing-hidden drawing) (pdf-get dict "/OC")))
                            (cons (list "/OC" t (third (first outer)) (fourth (first outer))) outer)
                            outer)))
             (cond ((name-p subtype "/Image")
                    (setf (content-reading-tags reading) tags)
                    (unwind-protect (place-picture reading (subseq (first operands) 1) number dict from end)
                      (setf (content-reading-tags reading) outer)))
                   ((not (name-p subtype "/Form")))
                   ((>= (content-reading-depth reading) *deepest-form*)
                    (note-unread reading "draws forms within forms more than ~d deep (object ~d): those deeper were ~
                                          not read"
                                 *deepest-form* number))
                   (t
                    (multiple-value-bind (data why) (stream-data pdf object)
                      (if (or (null data) why)
                          (note-unread reading "draws a form, object ~d, that was not read: ~a" number
                                       (or why "it has no content"))
                          (let ((matrix (numbers-of pdf revision (pdf-get dict "/Matrix")))
                                (resources (dref pdf revision dict "/Resources"))
                                (inner (copy-state (content-reading-state reading))))
                            (when (matrix-p matrix) (setf (state-ctm inner) (matrix-times matrix (state-ctm inner))))
                            (form-clip inner (box-of pdf revision (pdf-get dict "/BBox")))
                            (read-content drawing data
                                          (if (pdf-dictionary-p resources)
                                              resources
                                              (content-reading-resources reading))
                                          inner (content-stream-at reading from) number
                                          (1+ (content-reading-depth reading)) nil tags))))))))))

(defun form-clip (state box)
  "Clip STATE, the graphics state a form is drawn in, to BOX, the form's
/BBox (x0 y0 x1 y1) in its own units, as every reader clips a form; nothing
when BOX is NIL."
  (when box
    (destructuring-bind (x0 y0 x1 y1) box
      (let ((corners (loop for (x y) in (list (list x0 y0) (list x1 y0) (list x1 y1) (list x0 y1))
                           collect (multiple-value-bind (px py) (apply-matrix (state-ctm state) x y) (cons px py)))))
        (setf (state-clip state) (box-intersection (state-clip state) (box-around corners)))
        (let ((outline (outline-of (reverse corners) '(0) '() nil)))
          (when outline (push outline (state-clips state))))))))

(defun count-operator (drawing)
  "Count one operator more read into DRAWING; NIL when that is past the most
it may read, which is noted: in the PDF when all pages' operators are
spent, else among the page's problems."
  (or (<= (incf (page-drawing-operators drawing)) (page-drawing-most drawing))
      (progn (if (< (page-drawing-left drawing) *most-operators*)
                 (note-all-operators (page-drawing-pdf drawing))
                 (pushnew (format nil "page ~d draws more than ~:d operators: the rest were not read"
                                  (1+ (page-index (page-drawing-page drawing))) *most-operators*)
                          (page-drawing-problems drawing) :test #'string=))
             nil)))

(defun read-content (drawing data resources state stream source depth &optional segments tags)
  "Read into DRAWING (PAGE-DRAWING) what the content DATA draws with RESOURCES
from the graphics STATE: the content stream index STREAM, drawn by the object
SOURCE (:page for a page's own), DEPTH forms deep; SEGMENTS, for a page's
content streams joined, a vector of (START END NUMBER INDEX) of DATA, in order;
TAGS, the marked content open around it, as CONTENT-READING keeps it, for a
form. Nothing is read once the octets decoded in all are spent (SPEND-DECODED),
and no more once the operators are (COUNT-OPERATOR)."
  (when (spend-decoded (page-drawing-pdf drawing) (length data))
    (let ((reading (make-content-reading drawing resources state stream source depth segments))
          (*pdf-string-limit* *longest-shown-string*))
      (setf (content-reading-tags reading) tags)
      (block reading
        (map-pdf-content
         (lambda (operator operands from end)
           (unless (count-operator drawing)
             (return-from reading))
           ;; the operator as a keyword, found once, then compared by identity; one the file's values make
           ;; fail costs that operator alone, said among the page's problems
           (let ((key (and (stringp operator) (find-symbol operator :keyword))))
             (handler-case
                 (progn
                   (when (member key '(:|m| :|l| :|c| :|v| :|y| :|re|))
                     (unless (content-reading-path-from reading) (setf (content-reading-path-from reading) from)))
                   (when (member key '(:|BT| :|Td| :|TD| :|Tm| :|T*|))
                     (setf (content-reading-anchor reading) from))
                   (when (and (zerop depth) (member key '(:|Tj| :|TJ| :|'| :|"|)))
                     (count-spellings (page-drawing-spellings drawing) data operands from end))
                   (state-operator reading key operands from end)
                   (path-operator reading key operands end)
                   (text-operator reading key operands from end)
                   (tag-operator reading key operands)
                   (object-operator reading key operands from end))
               (error (e)
                 (pushnew (format nil "page ~d: the operator ~a at ~:d of its content could not be followed: ~a"
                                  (1+ (page-index (page-drawing-page drawing)))
                                  (shorten-string (princ-to-string operator) 20 :one-line t) from
                                  (shorten-string (princ-to-string e) 160 :one-line t))
                          (page-drawing-problems drawing) :test #'string=)))))
         data :limit *most-operators*)))))

(defun page-content-joined (drawing)
  "The content streams of DRAWING's page joined in one, a line end between
each, as two values: the octets and a vector of (START END NUMBER INDEX)
for each stream; NIL when none could be read. What could not be read is
added to its problems; those past *PALIMPSEST-LARGEST-STREAM* in all are
not read."
  (let* ((pdf (page-drawing-pdf drawing)) (revision (page-drawing-revision drawing))
         (p (1+ (page-index (page-drawing-page drawing))))
         (pieces '()) (segments '()) (at 0))
    (flet ((problem (control &rest arguments)
             (push (apply #'format nil control arguments) (page-drawing-problems drawing))))
      (loop for number in (page-contents (page-drawing-page drawing)) for stream from 0
            do (let ((object (revision-object pdf revision number)))
                 (if (null object)
                     (problem "page ~d's content stream, object ~d, is not in the file" p number)
                     (multiple-value-bind (data why) (stream-data pdf object)
                       (cond ((or (null data) why)
                              (problem "page ~d's content stream, object ~d: ~a" p number (or why "empty")))
                             ((> (+ at (length data)) *palimpsest-largest-stream*)
                              (problem "page ~d's content streams together decode to more than ~:d octets ~
                                        (*palimpsest-largest-stream*): those from object ~d on were not read"
                                       p *palimpsest-largest-stream* number)
                              (loop-finish))
                             (t (push (list at (+ at (length data)) number stream) segments)
                                (push data pieces)
                                (incf at (1+ (length data))))))))))
    (when segments
      (values (joined-content (nreverse pieces) at) (coerce (nreverse segments) 'vector)))))

(defun page-marks (pdf revision page)
  "What PAGE draws in REVISION, in the order drawn (a vector of MARK), as a
second value what could not be read of it, in words, noted in PDF too
\(NOTE) for the report to say, and as a third how the strings its own
content streams show are spelled (COUNT-SPELLINGS), as a fourth the outlines
it draws and does not fill, marks of kind :stroke in the order drawn. Its
operators are counted against *MOST-OPERATORS-IN-ALL*, and once that is reached no more
is read: that is noted in PDF, and nothing is drawn."
  (let ((left (- *most-operators-in-all* (getf (pdf-cache pdf) :operators-read 0))))
    (unless (plusp left)
      (note-all-operators pdf)
      (return-from page-marks (values (make-array 0 :adjustable t :fill-pointer 0) '() nil
                                      (make-array 0 :adjustable t :fill-pointer 0))))
    (let ((drawing (make-page-drawing pdf revision page (min *most-operators* left) left (hidden-layers pdf revision))))
      (multiple-value-bind (data segments) (page-content-joined drawing)
        (when segments
          (read-content drawing data (page-resources page) (make-state) 0 :page 0 segments)))
      (incf (getf (pdf-cache pdf) :operators-read 0)
            (min (page-drawing-operators drawing) (page-drawing-most drawing)))
      (dolist (problem (page-drawing-problems drawing))
        (note pdf "In revision ~d, ~a" (1+ (revision-index revision)) problem))
      (values (page-drawing-marks drawing) (reverse (page-drawing-problems drawing))
              (page-drawing-spellings drawing) (page-drawing-strokes drawing)))))

(defun marks-of (pdf revision page)
  "What PAGE draws in REVISION (PAGE-MARKS), kept to be used again while the
pages kept draw no more than *MOST-MARKS-KEPT* marks together, those kept
longest let go first."
  (let* ((cache (kept-for-pdf (pdf :marks) (make-hash-table :test 'equal)))
         (key (list (revision-index revision) (page-index page)))
         (kept (gethash key cache)))
    (if kept
        (values-list kept)
        (let* ((read (multiple-value-list (page-marks pdf revision page)))
               (size (max 1 (length (first read))))
               ;; the keys kept, the oldest first: (FIRST . LAST) of a list
               (queue (or (getf (pdf-cache pdf) :marks-queue)
                          (setf (getf (pdf-cache pdf) :marks-queue) (cons nil nil)))))
          (when (<= size *most-marks-kept*)
            (loop while (and (car queue) (> (+ (getf (pdf-cache pdf) :marks-kept 0) size) *most-marks-kept*))
                  do (let ((oldest (pop (car queue))))
                       (decf (getf (pdf-cache pdf) :marks-kept) (max 1 (length (first (gethash oldest cache)))))
                       (remhash oldest cache)))
            (let ((cell (list key)))
              (if (car queue) (setf (cddr queue) cell) (setf (car queue) cell))
              (setf (cdr queue) cell))
            (incf (getf (pdf-cache pdf) :marks-kept 0) size)
            (setf (gethash key cache) read))
          (values-list read)))))

(defun mark-objects (mark)
  "The object numbers of the pictures MARK draws: those of its strips, in the
order of its rows, for a picture joined from strips (MARK-STRIPS), else its
own alone."
  (if (mark-strips mark) (mapcar (lambda (s) (mark-object (first s))) (mark-strips mark)) (list (mark-object mark))))

(defun pictures-of (pdf revision &key (keep (constantly t)) join)
  "The pictures the pages of REVISION draw, each once however many pages draw
it, in the order of the pages, as (MARK PAGE): the first place each is drawn
of those KEEP, called with the page and the mark, is true for. JOIN, when
given, is called with the pictures a page draws, a list of marks, and gives
those to take instead, such as a page's strips joined into one picture; a
picture so made is the same however many pages draw it when its strips are
the same pictures."
  (let ((seen (make-hash-table :test 'equal)) (out '()))
    (dolist (page (pages-of pdf revision) (nreverse out))
      (let ((pictures (loop for m across (marks-of pdf revision page)
                            when (and (eq (mark-kind m) :image) (mark-object m)) collect m)))
        (dolist (m (if join (funcall join pictures) pictures))
          (let ((key (if (mark-strips m) (mark-objects m) (mark-object m))))
            (when (and (not (gethash key seen)) (funcall keep page m))
              (setf (gethash key seen) t)
              (push (list m page) out))))))))

;;; Text in lines

(defun page-lines-of (marks)
  "MARKS' text runs in lines: each a list of marks on one baseline, top first."
  (let ((runs (sort (remove-if-not (lambda (m) (eq (mark-kind m) :text)) (coerce marks 'list)) #'> :key #'mark-y0))
        (lines '()))
    (dolist (run runs)
      (let ((line (first lines)))
        (if (and line (<= (abs (- (mark-y0 (first line)) (mark-y0 run))) (* 0.5 (max 1 (mark-size run)))))
            (push run (first lines))
            (push (list run) lines))))
    (nreverse (mapcar (lambda (line) (sort line #'< :key #'mark-x0)) lines))))

(defun line-text (line &optional drawn)
  "The text LINE, runs on one baseline from left to right (PAGE-LINES-OF),
shows, as two values: the runs' text joined, a space between those further
apart than a fifth of their size; and a vector giving, for each character,
the run it is of, or the gap between two runs, as (GAP . SIZE), for a space
put between them. With DRAWN, each run's text as its glyphs draw it where
that differs from what copying gives (MARK-DRAWN)."
  (let ((text (make-string-output-stream)) (runs (make-array 0 :adjustable t :fill-pointer 0)))
    (loop for previous = nil then run
          for run in line
          do (let ((gap (and previous (- (mark-x0 run) (mark-x1 previous)))))
               (when (and gap (> gap (* 0.2 (max 1 (mark-size run)))))
                 (write-char #\Space text)
                 (vector-push-extend (cons gap (max 1 (mark-size run))) runs)))
             (let ((shown (or (and drawn (mark-drawn run)) (mark-text run))))
               (write-string shown text)
               (loop repeat (length shown) do (vector-push-extend run runs))))
    (values (get-output-stream-string text) runs)))

(defun text-lines (marks)
  "The text MARKS show, as lines in reading order (PAGE-LINES-OF), each as
LINE-TEXT joins it."
  (loop for line in (page-lines-of marks)
        for text = (string-trim " " (line-text line))
        when (plusp (length text)) collect text))

(defun shown-place (page x y)
  "How far right and how far down the point X Y is on PAGE as it is shown,
turned clockwise by its /Rotate, each from 0 to 1 across its media box: two
values."
  (destructuring-bind (x0 y0 x1 y1) (page-media page)
    (let ((u (/ (- x x0) (max 1 (- x1 x0)))) (v (/ (- y1 y) (max 1 (- y1 y0)))))
      (case (mod (round (or (page-rotate page) 0) 90) 4)
        (1 (values (- 1 v) u))
        (2 (values (- 1 u) (- 1 v)))
        (3 (values v (- 1 u)))
        (t (values u v))))))

(defun place-words (page x y)
  "Where the point X Y is on PAGE as it is shown, turned by its /Rotate, in
words: near the top left, in the middle, at the bottom right..."
  (multiple-value-bind (right low) (shown-place page x y)
    (let ((across (floor (* 3 right)))
          (down (floor (* 3 low))))
      (let ((h (case (max 0 (min 2 across)) (0 "left") (1 "centre") (t "right")))
            (v (case (max 0 (min 2 down)) (0 "top") (1 "middle") (t "bottom"))))
        (cond ((and (string= h "centre") (string= v "middle")) "in the middle")
              ((string= h "centre") (format nil "at the ~a" v))
              ((string= v "middle") (format nil "at the ~a" h))
              (t (format nil "near the ~a ~a" v h)))))))

(defun colour-words (colour)
  "COLOUR, (red green blue), in words: white, black, grey, or its values."
  (cond ((null colour) "a colour not known")
        ((nearly-white-p colour) "white")
        ((nearly-black-p colour) "black")
        ((< (- (reduce #'max colour) (reduce #'min colour)) 0.03) (format nil "grey (~,2f)" (first colour)))
        (t (format nil "red ~,2f, green ~,2f, blue ~,2f" (first colour) (second colour) (third colour)))))

(defun point-words (page x y)
  "The point X Y on PAGE, in points from the page's bottom left, in words:
where it is and where on the page that lies."
  (format nil "at x ~d, y ~d, ~a" (round x) (round y) (place-words page x y)))

(defun box-words (page x0 y0 x1 y1)
  "The box X0 Y0 X1 Y1 on PAGE, in points from the page's bottom left, in
words: its width and height, where its corner is and where on the page that
lies."
  (format nil "~d by ~d pt ~a" (round (- x1 x0)) (round (- y1 y0)) (point-words page x0 y0)))

(defun mark-words (page mark)
  "MARK, a thing PAGE draws, in words with where it is, in points from the page's bottom left."
  (let ((box (box-words page (mark-x0 mark) (mark-y0 mark) (mark-x1 mark) (mark-y1 mark))))
    (ecase (mark-kind mark)
      (:text (format nil
                     "text ~s ~a, ~,1f pt~@[ in ~a~]"
                     (shorten-string (mark-text mark) 80 :one-line t)
                     (point-words page (mark-x0 mark) (mark-y0 mark))
                     (mark-size mark)
                     (and (mark-font mark) (font-base (mark-font mark)))))
      (:fill (format nil "~a ~a, ~a"
                     (cond ((equal (mark-text mark) "rectangle") "a filled rectangle")
                           ((shading-mark-p mark) "a shading")
                           (t "a filled shape"))
                     box (colour-words (mark-colour mark))))
      (:image (format nil "picture ~a~@[ (object ~d)~] ~a" (mark-text mark) (mark-object mark) box)))))

(defun mark-key (mark)
  "What MARK is, for telling whether two revisions draw the same: its kind, text, place and colour, rounded."
  (list (mark-kind mark) (mark-text mark) (round (mark-x0 mark)) (round (mark-y0 mark))
        (round (mark-width mark)) (round (mark-height mark))
        (mapcar (lambda (c) (round (* 20 c))) (mark-colour mark)) (mark-mode mark)))

(defun drawing-diff (old new)
  "What NEW (marks) draws that OLD does not, and what OLD drew that NEW does
not, as two lists of marks, in drawing order."
  (let ((counts (make-hash-table :test 'equal)))
    (loop for m across old do (incf (gethash (mark-key m) counts 0)))
    (let ((added (loop for m across new
                       for key = (mark-key m)
                       if (plusp (gethash key counts 0)) do (decf (gethash key counts))
                       else collect m)))
      (clrhash counts)
      (loop for m across new do (incf (gethash (mark-key m) counts 0)))
      (values added
              (loop for m across old
                    for key = (mark-key m)
                    if (plusp (gethash key counts 0)) do (decf (gethash key counts))
                    else collect m)))))
