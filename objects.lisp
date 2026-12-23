;;;; objects.lisp --- Pictures, annotations, forms, layers, pages across saves, actions, embedded files, encryption.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:palimpsest)

;;; Pictures

(defun sorted-position-after (numbers limit &key below)
  "How many of NUMBERS, a vector sorted from the least, are no more than
LIMIT; with BELOW, how many are less than LIMIT."
  (bisect (middle 0 (length numbers))
    (if below (< (aref numbers middle) limit) (<= (aref numbers middle) limit))))

(defun picture-jpeg-sections (pdf revision mark)
  "What the JPEG picture MARK of REVISION draws says of itself, as the
sections JPEG-METADATA gives (its EXIF and comments), read as data and
never as a picture; NIL when it is no JPEG or says nothing."
  (let ((filters (mapcar #'car (pdf-stream-filters (mark-dict mark)))))
    (when (and filters (mark-object mark) (jpeg-filter-p (car (last filters))))
      (let ((data (jpeg-picture-head pdf revision mark)))
        (and data (remove "" (ignore-errors (jpeg-metadata data)) :test #'string=))))))

(defun check-images (pdf revision)
  "Pictures unlike the others, pictures added later, and what JPEG pictures say of the programs that made them."
  (let ((images (pictures-of pdf revision)) (out '()))
    (flet ((props (m) (let ((d (mark-dict m)))
                        (list (format nil "~{~a~^ ~}" (mapcar #'car (pdf-stream-filters d)))
                              (let ((cs (pdf-get d "/ColorSpace")))
                                (cond
                                  ((null cs) "none")
                                  ((stringp cs) cs)
                                  ((pdf-ref-p cs)
                                   (let ((v (deref pdf revision cs)))
                                     (if (stringp v) v (princ-to-string (first (pdf-array-items v))))))
                                  (t (princ-to-string (first (pdf-array-items cs))))))
                              (or (pdf-get d "/BitsPerComponent") "none"))))
           (dpi (m) (let ((w (pdf-get (mark-dict m) "/Width")) (placed (mark-width m)))
                      (and (realp w) (> placed 1) (/ w (/ placed 72))))))
      (let ((ways '()))
        ;; each way a picture is kept unlike the others, (PICTURE WORDS RULE)
        (when (>= (length images) 3)
          (loop with all = (mapcar (lambda (i) (props (first i))) images)
                for k below 3 for what in '("compression" "colour space" "bit depth")
                do (let* ((values (map 'vector (lambda (p) (nth k p)) all))
                          (counts (make-hash-table :test 'equal))
                          (shared (progn (loop for v across values do (incf (gethash v counts 0)))
                                         (loop for c being the hash-values of counts maximize c))))
                     (loop for i in images for v across values
                           ;; a value no other picture has, while nearly all the others share one
                           when (and (= 1 (gethash v counts)) (>= shared (* 2/3 (1- (length values)))))
                             do (push (list i (format nil "a ~a (~a)" what v)
                                            (concatenate 'string "pictures made by one program for one document "
                                                         "share their compression, colour space and bit depth"))
                                      ways))))
          (let* ((each (mapcar (lambda (i) (dpi (first i))) images))
                 (resolutions (sort (coerce (remove nil each) 'vector) #'<)))
            (when (plusp (length resolutions))
              (let ((middle (aref resolutions (floor (length resolutions) 2))))
                (loop for i in images for r in each
                      ;; no other picture's resolution from half its own to twice it
                      when (and r
                                (= 1
                                   (- (sorted-position-after resolutions (* 2 r))
                                      (sorted-position-after resolutions (/ r 2) :below t))))
                        do (push (list i (format nil "a resolution of about ~d pixels to the inch (the others about ~
                                                      ~d)"
                                                 (round r) (round middle))
                                       "pictures of one scan or one program share a resolution")
                                 ways))))))
        (dolist (i (remove-duplicates (mapcar #'first ways) :from-end t))
          (let ((own (reverse (remove i ways :key #'first :test-not #'eq))) (m (first i)))
            (push (found :record (format nil "The picture ~a (object ~d) on page ~d has ~{~a~^, ~} unlike the other ~
                                              pictures: kept otherwise, as a scanner's layers or a grey page among ~
                                              colour ones are, or put in from elsewhere, as a signature, stamp or ~
                                              logo is; for the record."
                                         (mark-text m) (mark-object m) (1+ (page-index (second i)))
                                         (mapcar #'second own))
                         :rule (format nil "~@(~{~a~^; ~}~). Honest scans keep their pictures so too, a scanner's ~
                                            layers or grey pages beside colour ones, so a picture kept otherwise is ~
                                            for the record; one added in a later save is worth a look."
                                       (remove-duplicates (mapcar #'third own) :test #'string=))
                         :revision (revision-index revision)
                         :page (1+ (page-index (second i)))
                         :objects (list (mark-object m))
                         :evidence (append (object-evidence pdf revision (mark-object m))
                                           (mark-evidence pdf revision m "the picture"))
                         :method :picture-pasted)
                  out))))
      (dolist (i images)
        (destructuring-bind (m page) i
          (let ((written (written-in pdf revision (mark-object m))))
            (when (and written (plusp (revision-index written)))
              (push (found :look (format nil "The picture ~a (object ~d) on page ~d was added in ~a."
                                         (mark-text m)
                                         (mark-object m)
                                         (1+ (page-index page))
                                         (revision-name written))
                           :rule (concatenate 'string "A picture whose object was written in a later save was put on "
                                                      "the page after it was made.")
                           :revision (revision-index written)
                           :page (1+ (page-index page))
                           :objects (list (mark-object m))
                           :details (list (format nil "drawn: ~a" (mark-words page m)))
                           :evidence (append (object-evidence pdf revision (mark-object m))
                                             (mark-evidence pdf revision m "the picture"))
                           :method :picture-pasted :kind :picture-added)
                    out)))
          (let ((sections (picture-jpeg-sections pdf revision m)))
            (when sections
              (let ((later (picture-dated-later pdf revision m page sections)))
                (when later (push later out)))
              (let* ((text (format nil "~{~a~}" sections))
                     (tools (tools-in text)))
                (push (found (if tools :look :record)
                             (format nil "The JPEG picture ~a (object ~d) on page ~d keeps metadata of its own~@[, ~
                                          naming ~{~a~^, ~}~]: it was made or edited elsewhere."
                                     (mark-text m) (mark-object m) (1+ (page-index page)) (mapcar #'second tools))
                             :kind :picture-metadata
                             :rule (concatenate 'string "A JPEG made by a camera or a picture editor keeps EXIF "
                                                        "and comments; read as data, never as a picture.")
                             :revision (revision-index revision)
                             :page (1+ (page-index page))
                             :objects (list (mark-object m))
                             :details (loop for line in (uiop:split-string text :separator '(#\Newline))
                                            when (plusp (length line))
                                            collect line)
                             :evidence (object-evidence pdf revision (mark-object m))
                             :method :picture-pasted)
                      out))))))
      out)))

;;; Annotations, forms, layers

(defparameter *content-like-annotations*
  '("/FreeText" "/Stamp" "/Square" "/Circle" "/Ink" "/Polygon" "/PolyLine" "/Line" "/Redact" "/Caret")
  "The kinds of annotation that can look like part of the page.")

(defun annotation-flags (pdf revision annotation)
  "The flags (/F) of the dictionary ANNOTATION as REVISION of PDF has them,
as an integer: a reference followed, and a real with no fraction read as its
integer, as readers do (2.0 is 2); 0 when it has none or they are no such
number."
  (let ((flags (dref pdf revision annotation "/F")))
    (cond ((integerp flags) flags)
          ((and (realp flags) (= flags (fround flags))) (round flags))
          (t 0))))

(defun hidden-flags-p (flags &key invisible)
  "True when FLAGS, an annotation's flags as ANNOTATION-FLAGS reads them,
hide it from view: its hidden bit (2) or its no-view bit (32) set, and with
INVISIBLE its invisible bit (1) too, which hides an annotation of a kind the
reader does not know. A negative is read as two's complement, as a reader
taking /F as a 32-bit integer does: -2 has the hidden bit set."
  (logtest flags (if invisible 35 34)))

(defun annotation-lines (pdf revision page)
  "What is laid over PAGE in REVISION, a line for each annotation but a popup:
its kind, what it says (a form field its name and value), its colours for a
shape, where it lies, and whether it is hidden; so that two revisions' can be
set side by side, as their text is."
  (loop for value in (page-annots page)
        for annot = (deref pdf revision value)
        for subtype = (and (pdf-dictionary-p annot) (pdf-get annot "/Subtype"))
        when (and (name-text subtype) (not (string= subtype "/Popup")))
          collect (let* ((box (box-of pdf revision (pdf-get annot "/Rect")))
                         (contents (let ((c (dref pdf revision annot "/Contents")))
                                     (and (stringp c) (plusp (length c)) c)))
                         (field (let ((name (dref pdf revision annot "/T"))) (and (stringp name) name)))
                         (stamp (name-text (pdf-get annot "/Name")))
                         (fill (let ((c (deref pdf revision (pdf-get annot "/IC"))))
                                 (and (consp c) (every #'realp c) c)))
                         (flags (annotation-flags pdf revision annot)))
                    (format nil "~a~@[ ~a~]~@[ field ~s~]~@[ = ~s~]~@[ ~s~]~@[, filled ~a~]~@[ at ~{~d,~d to ~
                                 ~d,~d~}~]~:[~;, hidden~]"
                            (name-text subtype) stamp field (and field (field-value pdf revision annot))
                            (and contents (shorten-string contents 100 :one-line t))
                            (and fill (= (length fill) 3) (colour-words fill))
                            (and box (mapcar #'round box))
                            (hidden-flags-p flags :invisible t)))))

(defun check-annotations (pdf revision)
  "Annotations that look like the page, added later, hidden, or marked for redaction and never applied."
  (let ((out '()))
    (dolist (page (pages-of pdf revision))
      (dolist (value (page-annots page))
        (guarding-item (out "an annotation of page ~d" (1+ (page-index page)))
          (let* ((annot (deref pdf revision value)) (number (pdf-ref-p value))
                 (subtype (pdf-get annot "/Subtype")) (flags (annotation-flags pdf revision annot))
                 (p (1+ (page-index page)))
                 (written (and number (written-in pdf revision number)))
                 (later (and written (plusp (revision-index written))))
                 (box (box-of pdf revision (pdf-get annot "/Rect")))
                 (evidence (and number (object-evidence pdf revision number)))
                 (contents (let ((c (dref pdf revision annot "/Contents")))
                             (and (stringp c) (shorten-string c 80 :one-line t)))))
            (when (and (stringp subtype) (member subtype *content-like-annotations* :test #'string=))
              (push (found (if later :look :record)
                           (format nil "A~:[~;n~] ~a annotation~@[ (object ~d)~] lies on page ~d~:[~;~:*, added in ~
                                        ~a~]~@[, saying ~s~]: it can look like part of the page, but is laid over it."
                                   (find (char subtype 1) "AEIOU") (subseq subtype 1) number p
                                   (and later (revision-name written)) contents)
                           :rule (concatenate 'string "Annotations are drawn over a page, not part of its content; "
                                                      "text boxes, stamps, shapes and ink can pass for the page "
                                                      "itself.")
                           :revision (if written (revision-index written) (revision-index revision))
                           :page p
                           :objects (and number (list number))
                           :details (and box (list (format nil "its box ~a" (apply #'box-words page box))))
                           :evidence evidence :method :annotation-overlay)
                    out))
            (when (name-p subtype "/Redact")
              (push (found :look (format nil "A redaction on page ~d was marked but never applied: what it covers is ~
                                              still in the page." p)
                           :rule (concatenate 'string "A Redact annotation marks what is to be removed; until it is "
                                                      "applied, the content beneath stays.")
                           :revision (revision-index revision)
                           :page p
                           :objects (and number (list number))
                           :evidence evidence)
                    out))
            (when (hidden-flags-p flags :invisible t)
              (push (found :look (format nil "A~:[~;n~] ~@[~a ~]annotation on page ~d is hidden from view (its flags ~
                                              are ~d)."
                                         ;; the article as the next word wants it, the kind or "annotation"
                                         (let ((kind (or (name-text subtype) "")))
                                           (or (zerop (length kind)) (find (char kind 0) "AEIOU")))
                                         (name-text subtype)
                                         p
                                         flags)
                           :rule "An annotation with its Invisible, Hidden or NoView flag set is not shown."
                           :revision (revision-index revision) :page p :objects (and number (list number))
                           :evidence (and number (key-evidence pdf revision number "/F")) :method :hidden-text)
                    out))))))
    out))

(defun field-value (pdf revision dict)
  "The value of the form field DICT, as text."
  (let ((v (dref pdf revision dict "/V")))
    (cond
      ((null v) nil)
      ((stringp v) v)
      ((pdf-dictionary-p v) (if (pdf-get v "/ByteRange") "(a signature)" "(a dictionary)"))
      ((consp v) (format nil "[~{~a~^ ~}]" (mapcar (lambda (item) (if (stringp item) item (princ-to-string item)))
                                                   (pdf-array-items v))))
      (t (princ-to-string v)))))

(defun check-forms (pdf)
  "Form fields whose values changed from one save to the next, and XFA forms."
  (let ((out '()))
    (loop for r across (pdf-revisions pdf)
          for before = nil then previous
          for previous = r
          do (when before
               (let ((old (make-hash-table :test 'equal)))
                 (dolist (field (reverse (form-fields pdf before))) (setf (gethash (first field) old) field))
                 (dolist (field (form-fields pdf r))
                   (destructuring-bind (name number dict) field
                     (let* ((then (gethash name old))
                            (a (and then (field-value pdf before (third then)))) (b (field-value pdf r dict)))
                       (when (and then (not (equal a b)))
                         (push (found :look (format nil "The form field ~s changed in ~a: ~:[empty~;~:*~s~], before ~
                                                         ~:[empty~;~:*~s~]."
                                                    name
                                                    (revision-name r)
                                                    b
                                                    a)
                                      :rule (concatenate 'string "A field's /V is its value; a later save with another "
                                                                 "value changed what the form says.")
                                      :revision (revision-index r) :objects (and number (list number))
                                      :evidence (and number (append (key-evidence pdf r number "/V")
                                                                    (key-evidence pdf before (second then) "/V"))))
                               out)))))))
             (let ((form (dref pdf r (catalogue pdf r) "/AcroForm")))
               (when (and (pdf-get form "/XFA") (= (revision-index r) (1- (length (pdf-revisions pdf)))))
                 (push (found :look (format nil "The form is an XFA form: what it shows depends on the program reading ~
                                                 it, and can differ from the PDF's own pages.")
                              :rule (concatenate 'string "An /XFA entry in the form holds an XML form that some "
                                                         "readers draw in place of the pages.")
                              :revision (revision-index r))
                       out))))
    out))

(defun check-layers (pdf revision)
  "Layers (optional content groups) off as the file opens."
  (let ((hidden (hidden-layers pdf revision)))
    (when hidden
      (list (found :look (format nil "~d layer~:p ~:*~[~;is~:;are~] off as the file opens (~{~a~^, ~}): content there ~
                                      is not shown."
                                 (length hidden)
                                 (mapcar (lambda (n) (let ((name (dref pdf
                                                                       revision
                                                                       (deref pdf revision (list :ref n 0))
                                                                       "/Name")))
                                                       (if (stringp name) name (format nil "object ~d" n)))) hidden))
                   :rule (concatenate 'string "The catalogue's /OCProperties /D /OFF (or /BaseState /OFF) lists "
                                              "optional content that is hidden as standard.")
                   :revision (revision-index revision) :objects hidden
                   :evidence (loop for n in hidden repeat 6 append (object-evidence pdf revision n)))))))

;;; Pages across saves

(defun check-pages (pdf)
  "Pages added, removed or put in another order between saves; pages unlike the others; page labels changed."
  (let ((out '()))
    (loop for r across (pdf-revisions pdf)
          for before = nil then previous
          for previous = r
          do (job-check-stop)
             (when before
               (let ((old (remove nil (mapcar #'page-number (pages-of pdf before))))
                     (new (remove nil (mapcar #'page-number (pages-of pdf r)))))
                 (let ((added (numbers-not-in new old)) (removed (numbers-not-in old new)))
                   (when (or added removed)
                     (push (found :look (format nil "~@(~a~) ~@[adds ~d page~:p~]~:[~; and ~]~@[removes ~d page~:p~]: ~
                                                     the document now has ~d."
                                                (revision-name r)
                                                (and added (length added))
                                                (and added removed)
                                                (and removed (length removed))
                                                (length new))
                                  :rule (concatenate 'string "Each save's page tree lists its pages; set beside the "
                                                             "save before, pages appear and go.")
                                  :revision (revision-index r)
                                  :objects (sort (append added removed) #'<)
                                  :method :pages-changed)
                           out))
                   (when (and (null added) (null removed) (not (equal old new)))
                     (push (found :look (format nil "~@(~a~) puts the pages in another order." (revision-name r))
                                  :rule "The order of a page tree's kids is the order of the pages."
                                  :revision (revision-index r) :objects new :method :pages-changed)
                           out))))
               (let ((a (princ-to-string (dref pdf before (catalogue pdf before) "/PageLabels")))
                     (b (princ-to-string (dref pdf r (catalogue pdf r) "/PageLabels"))))
                 (unless (string= a b)
                   (push (found :look (format nil "~@(~a~) changes the page labels (the page numbers the reader shows)."
                                              (revision-name r))
                                :rule "The catalogue's /PageLabels names the numbers pages are shown with."
                                :revision (revision-index r))
                         out)))))
    (let* ((last (last-revision pdf)) (pages (pages-of pdf last)))
      (when (>= (length pages) 3)
        (flet ((odd (key words)
                 ;; a page is odd when its value is its own and every other page shares one value
                 (let ((counts (make-hash-table :test 'equal)) (values (mapcar key pages)))
                   (dolist (v values) (incf (gethash v counts 0)))
                   (job-check-stop)
                   (loop for page in pages for v in values
                         when (and (= 2 (hash-table-count counts)) (= 1 (gethash v counts)))
                         do (push (found :look (format nil "Page ~d has a ~a (~a) unlike every other page: put in from ~
                                                            another document." (1+ (page-index page)) words v)
                                         :rule "Pages of one document share their size and rotation."
                                         :revision (revision-index last)
                                         :page (1+ (page-index page))
                                         :objects (and (page-number page) (list (page-number page)))
                                         :evidence (and (page-number page)
                                                        (object-evidence pdf last (page-number page)))
                                         :method :pages-changed :kind :page-size)
                                  out)))))
          (odd
            (lambda (p)
              (format nil "~{~d~^ by ~}"
                      (list (round (- (third (page-media p)) (first (page-media p))))
                            (round (- (fourth (page-media p)) (second (page-media p)))))))
            "size")
          (odd (lambda (p) (format nil "~d°" (page-rotate p))) "rotation"))
        (let ((faces (mapcar (lambda (page)
                               (job-check-stop)
                               (remove-duplicates (loop for (nil . value)
                                                          in (page-font-entries pdf last page)
                                                        collect (font-base (font-of pdf last value)))
                                                  :test #'string=))
                             pages)))
          ;; a page is put in when it alone shares no font with any other page
          (when (every #'identity faces)
            (let ((pages-of-font (make-hash-table :test 'equal)))
              (dolist (f faces)
                (dolist (font f) (incf (gethash font pages-of-font 0))))
              (let ((alone (loop for page in pages for f in faces
                                 when (every (lambda (font) (= 1 (gethash font pages-of-font))) f)
                                   collect (cons page f))))
                (when (= 1 (length alone))
                  (destructuring-bind (page . f) (first alone)
                    (push (found :look (format nil "Page ~d shares no font with any other page (~{~a~^, ~}): put in ~
                                                    from another document." (1+ (page-index page)) f)
                                 :rule "Pages of one document share their fonts."
                                 :revision (revision-index last) :page (1+ (page-index page)) :method :pages-changed)
                          out)))))))))
    out))

(defparameter *anew-strings-least* 8
  "The least strings of a page that must be spelled as qpdf spells them and
as the page's maker does not, for the page to be taken as written anew
\(PAGES-WRITTEN-ANEW): one or two could be so by chance.")

(defparameter *anew-maker-share* 20
  "Of the strings of one spelling class on the pages made with a page, at
most one in this many may be spelled as qpdf spells them for the class to
tell the maker's hand from qpdf's (PAGES-WRITTEN-ANEW).")

(defparameter *maker-string-spellings*
  '(("libreoffice" (0 1 3) "every string in hex, its digits' letters capitals")
    ("openoffice" (0 1 3) "every string in hex, its digits' letters capitals"))
  "How programs that make PDFs spell the strings their pages show, each
\(WORDS CLASSES HOW): a file naming WORDS as its producer never spells a
string of CLASSES (STRING-SPELLING-CLASS) as qpdf does; HOW says the
program's way in words. See doc/measures.org.")

(defun page-font-keys (pdf revision page)
  "What tells the fonts PAGE of REVISION uses from other documents' fonts:
the number of each font's object, and the name of each subset with its tag
\(ABCDEF+Name); and as a second value, true when the page names a font and
every font it names is a subset tagged by number (NUMBERED-TAG-P). The fonts
of the forms it draws are not counted: the strings judged by them are those of
the page's own content."
  (let ((keys '()) (numbered t) (any nil))
    (loop for (nil . value) in (page-font-entries pdf revision page :forms nil)
          do (let ((font (font-of pdf revision value)))
               (setf any t)
               (when (font-number font) (pushnew (font-number font) keys))
               (when (font-subset font)
                 (pushnew (format nil "~a+~a" (font-subset font) (font-base font)) keys :test #'equal))
               (unless (and (font-subset font) (numbered-tag-p (font-subset font))) (setf numbered nil))))
    (values keys (and any numbered))))

(defun pages-written-anew (pdf revision)
  "The pages of REVISION whose content was written anew by qpdf's rule, each
\(PAGE COUNT WHY OTHERS): every string the page's own content streams show
is spelled as qpdf spells a string of a stream it has parsed and written
again (COUNT-SPELLINGS), COUNT of them, *ANEW-STRINGS-LEAST* at least, of a
class its maker spells otherwise. WHY is :pages when the maker's way is read
from OTHERS, the pages sharing a font's object or a tagged subset with it
whose strings of that class are not spelled so (all but one in
*ANEW-MAKER-SHARE*, ten at least); else the entry of
*MAKER-STRING-SPELLINGS* for the producer the file names, on a page all of
whose fonts are subsets tagged by number. O(pages times fonts)."
  (let* ((pages (pages-of pdf revision))
         (read (loop for page in pages
                     collect (progn (job-check-stop)
                                    (multiple-value-bind (keys numbered) (page-font-keys pdf revision page)
                                      (list page (nth-value 2 (marks-of pdf revision page)) keys numbered)))))
         (maker (let ((producer (string-downcase (or (info-text pdf revision "/Producer") ""))))
                  (find-if (lambda (entry) (search (first entry) producer)) *maker-string-spellings*)))
         ;; for each font key, the spellings of the pages using it that are not all qpdf's, and those pages
         (by-key (make-hash-table :test 'equal))
         (out '()))
    (flet ((others (counts) (loop for class below 4 sum (aref counts (1+ (* 2 class)))))
           (alike (counts classes) (loop for class in classes sum (aref counts (* 2 class)))))
      (loop for (page counts keys) in read
            when (and counts (plusp (others counts)))
              do (dolist (key keys)
                   (let ((kept (or (gethash key by-key)
                                   (setf (gethash key by-key) (list (make-array 8 :initial-element 0))))))
                     (map-into (first kept) #'+ (first kept) counts)
                     (push page (rest kept)))))
      (loop for (page counts keys numbered) in read
            when (and counts (zerop (others counts)))
              do (let ((by-pages (loop for key in keys
                                       for kept = (gethash key by-key)
                                       for telling = (and kept
                                                          (loop for class below 4
                                                                when (let ((alike (aref (first kept) (* 2 class)))
                                                                           (other (aref (first kept) (1+ (* 2 class)))))
                                                                       (and (>= other 10)
                                                                            (<= (* alike (1- *anew-maker-share*))
                                                                                other)))
                                                                  collect class))
                                       when (and telling (>= (alike counts telling) *anew-strings-least*))
                                         return (list page (alike counts telling) :pages (reverse (rest kept))))))
                   (cond (by-pages (push by-pages out))
                         ((and maker numbered (>= (alike counts (second maker)) *anew-strings-least*))
                          (push (list page (alike counts (second maker)) maker '()) out))))))
    (nreverse out)))

(defun check-pages-written-anew (pdf revision)
  "Pages whose content stream was taken apart and written again by qpdf or a
program built on it (PAGES-WRITTEN-ANEW): worth a look, the pages named."
  (let ((anew (pages-written-anew pdf revision)))
    (when anew
      (let* ((numbers (mapcar (lambda (entry) (1+ (page-index (first entry)))) anew))
             (others (sort (remove-duplicates (loop for entry in anew
                                                    append (mapcar (lambda (page) (1+ (page-index page)))
                                                                   (fourth entry))))
                           #'<))
             (maker (find-if #'consp anew :key #'third))
             (first-page (first (first anew))))
        (list (found :look
                     (format nil "The text of ~a is written as qpdf writes a content stream it has taken apart and ~
                                  written again: every string shown there is spelled by qpdf's rule~@[, where ~a~]~
                                  ~@[, where ~a~]. The operators there were open to change, in qpdf's QDF form or in ~
                                  a program built on qpdf (pikepdf is one); what was changed the stream cannot show."
                             (pages-words numbers :ranges t)
                             (and others
                                  (format nil "~a of the same making spell~:[~;s~] such strings another way"
                                          (pages-words others :ranges t) (null (rest others))))
                             (and maker
                                  (format nil "~a, named as the file's producer, its font subsets tagged as its own ~
                                               there, writes ~a"
                                          (info-text pdf revision "/Producer") (third (third maker)))))
                     :rule (concatenate 'string "qpdf spells each string of a content stream it writes again by one "
                                                "rule: in hex with small letters when an octet is under 24 or more "
                                                "than a fifth are not printable ASCII, else as a literal with \\n \\r "
                                                "\\t \\b \\f, escaped brackets and three-digit octal. The programs "
                                                "that make PDFs each spell strings their own way; a page all of whose "
                                                "strings follow qpdf's rule, beside pages of the same making or a "
                                                "named maker that do not, was written again after it was made. A "
                                                "file only saved again by qpdf keeps its content streams as they were.")
                     :revision (revision-index revision) :page (first numbers)
                     :tally (list (length numbers) "page" numbers)
                     :objects (loop for entry in anew append (page-contents (first entry)))
                     :details (append (loop for (page count) in anew
                                            collect (format nil "page ~d: ~:d string~:p spelled by qpdf's rule where ~
                                                                 the maker spells otherwise, none spelled another way"
                                                            (1+ (page-index page)) count))
                                      (and others
                                           (list (format nil "~a, of the same making (a font shared): strings spelled ~
                                                              the maker's way" (pages-words others :ranges t)))))
                     :evidence (loop for number in (page-contents first-page) repeat 2
                                     append (object-evidence pdf revision number))
                     :steps (list (format nil "Decode the content stream~p of page ~d (object~p ~{~d~^, ~}) and ~
                                               read the strings before Tj and TJ: (literal) and <hex>."
                                          (length (page-contents first-page)) (first numbers)
                                          (length (page-contents first-page)) (page-contents first-page))
                                  (concatenate 'string "Set them beside another page's, or beside a file the same "
                                                       "program made: the maker's own strings are spelled its way."))
                     :method :pdf-editor :kind :content-anew))))))

(defun numbers-not-in (numbers others)
  "Those of NUMBERS not among OTHERS, in their order."
  (let ((there (make-hash-table)))
    (dolist (n others) (setf (gethash n there) t))
    (remove-if (lambda (n) (gethash n there)) numbers)))

;;; Actions, embedded files, encryption

(defun dictionaries-within (value)
  "VALUE, when it is a dictionary, and every dictionary written inside it or
inside VALUE as an array, in its dictionaries and arrays, outermost first; not
those it refers to, which are objects of their own. Followed no deeper than 32,
as a file may nest without end."
  (let ((found '()))
    (labels ((walk (v depth)
               (when (< depth 32)
                 (cond ((pdf-dictionary-p v)
                        (push v found)
                        (loop for (nil . inner) in v do (walk inner (1+ depth))))
                       ((and (consp v) (not (pdf-ref-p v)))
                        (dolist (inner (pdf-array-items v)) (walk inner (1+ depth))))))))
      (walk value 0))
    (nreverse found)))

(defun action-words (pdf revision action)
  "What the dictionary ACTION in REVISION of PDF does, shortened: its address,
the file it names or the beginning of its script, which may be a stream of its
own; NIL when it says none."
  (flet ((words (key)
           (let ((value (dref pdf revision action key)))
             (cond ((stringp value) value)
                   ((pdf-dictionary-p value)
                    ;; a script kept as a stream, or a file specification
                    (let* ((number (pdf-ref-p (pdf-get action key)))
                           (object (and number (revision-object pdf revision number)))
                           (script (and object (pdf-indirect-get object :stream-start)
                                        (stream-prefix pdf object 100)))
                           (file (or (dref pdf revision value "/UF") (dref pdf revision value "/F"))))
                      (cond (script (octets-latin-1 script)) ((stringp file) file))))))))
    (let ((words (or (words "/URI") (words "/F") (words "/JS"))))
      (and words (shorten-string words 100 :one-line t)))))

(defun embedded-file (pdf revision value)
  "The file the file specification VALUE in REVISION of PDF embeds (its /EF),
as (NAME SIZE WRITTEN): its octets, NIL when not known, and the revision its
stream was written in, NIL when it has none."
  (let* ((ef (dref pdf revision value "/EF"))
         (stream-ref (or (pdf-get ef "/UF") (pdf-get ef "/F")))
         (stream (and (pdf-ref-p stream-ref) (revision-object pdf revision (second stream-ref))))
         (size (or (dref pdf revision (dref pdf revision (and stream (pdf-indirect-get stream :value)) "/Params")
                         "/Size")
                   (and stream
                        (pdf-indirect-get stream :stream-start)
                        (- (pdf-indirect-get stream :stream-end) (pdf-indirect-get stream :stream-start)))))
         (name (or (dref pdf revision value "/UF") (dref pdf revision value "/F"))))
    (list (if (stringp name) name "(no name)") (and (integerp size) size)
          (and stream (written-in pdf revision (pdf-indirect-get stream :number))))))

(defun check-actions (pdf revision)
  "JavaScript, actions on opening, programs launched, addresses, forms sent
and files embedded: named, never run or opened. An action or a file's
specification is found as an object of its own and written inside another, as
a link's /A and an annotation's /FS are."
  (let ((acts '()) (files '()) (failed '()))
    (dolist (n (live-numbers pdf revision))
      (guarding-item (failed "the actions of object ~d" n)
        (let* ((object (revision-object pdf revision n)) (value (and object (pdf-indirect-get object :value))))
          (dolist (action (dictionaries-within value))
            (when (and (pdf-get action "/EF") (not (name-p (dref pdf revision action "/Type") "/EmbeddedFile")))
              (push (cons n (embedded-file pdf revision action)) files))
            (let ((kind (dref pdf revision action "/S")))
              (when (and (stringp kind) (member kind '("/JavaScript"
                                                      "/Launch"
                                                      "/URI"
                                                      "/SubmitForm"
                                                      "/ImportData"
                                                      "/GoToR"
                                                      "/GoToE"
                                                      "/RichMediaExecute") :test #'string=))
                (push (list n (subseq kind 1) (action-words pdf revision action)) acts))))
          (when (pdf-dictionary-p value)
            (when (pdf-get value "/OpenAction") (push (list n "OpenAction" nil) acts))
            (when (and (pdf-get value "/AA") (not (pdf-get value "/FT")))
              (push (list n "AA (actions on events)" nil) acts))))))
    (append failed
     (loop for (strength kinds one many) in '((:look ("JavaScript"
                                                      "Launch"
                                                      "SubmitForm"
                                                      "ImportData"
                                                      "RichMediaExecute"
                                                      "AA (actions on events)")
                                               "that runs code, starts programs or sends data"
                                               "that run code, start programs or send data")
                                              (:record ("URI" "GoToR" "GoToE" "OpenAction")
                                               "that goes to places, in the file or outside it"
                                               "that go to places, in the file or outside it"))
           for some = (reverse (remove-if-not (lambda (a) (member (second a) kinds :test #'string=)) acts))
           when some
             collect (found strength
                            (format nil "The file holds ~d action~:p ~a (~{~a~^, ~}), named here and never run."
                                    (length some)
                                    (if (= 1 (length some)) one many)
                                    (remove-duplicates (mapcar #'second some) :test #'string= :from-end t))
                            :rule (concatenate 'string "Actions and JavaScript in a PDF act when it is opened or "
                                                       "clicked; they are named here, never run.")
                            :revision (revision-index revision) :objects (mapcar #'first some)
                            :details (loop for (n kind what) in some
                                           repeat 30
                                           collect (format nil "object ~d: ~a~@[ ~s~]" n kind what))
                            :evidence (loop for (n) in some
                                            repeat 10
                                            append (object-evidence pdf revision n))))
     (when files
       (setf files (nreverse files))
       (list (found (if (some (lambda (f) (and (fourth f) (plusp (revision-index (fourth f))))) files) :look :record)
                    (format nil "The file holds ~d embedded file~:p, never opened here: ~{~a~^, ~}."
                            (length files)
                            (mapcar #'second files))
                    :rule "A file specification with /EF keeps another file inside the PDF."
                    :revision (revision-index revision) :objects (mapcar #'first files)
                    :details (loop for (n name size written) in files
                                   collect (format nil "object ~d: ~a~@[, ~:d octets~]~@[, added in revision ~d~]"
                                                   n
                                                   name
                                                   size
                                                   (and written
                                                        (plusp (revision-index written))
                                                        (1+ (revision-index written)))))
                    :evidence (loop for (n) in files
                                    repeat 10
                                    append (object-evidence pdf revision n))))))))

(defun permission-words (p)
  "The permissions P, an encryption's /P, in words: what it does not allow."
  (let ((denied (loop for (bit words) in '((3 "printing")
                                          (4 "changing")
                                          (5 "copying")
                                          (6 "annotating")
                                          (9 "filling forms")
                                          (10 "extracting for accessibility") (11 "assembling") (12 "printing well"))
                      unless (logbitp (1- bit) p) collect words)))
    (if denied (format nil "it does not allow ~{~a~^, ~}" denied) "it allows everything")))

(defun check-encryption (pdf)
  "Encryption and its permissions, and encryption added in a later save."
  (let ((out '()))
    (loop for r across (pdf-revisions pdf)
          for before = nil then previous
          for previous = r
          do (let ((encrypt (dref pdf r (revision-trailer r) "/Encrypt")))
               (when (and encrypt (or (null before) (not (pdf-get (revision-trailer before) "/Encrypt"))))
                 (push (found (if before :look :record)
                              (format nil "~:[The file is encrypted~;~:*~@(~a~) encrypts the file~]~@[ (~{~a~^, ~})~]~
                                           ~@[; ~a~]: its streams and strings are not read here."
                                      (and before (revision-name r))
                                      (let ((filter (pdf-get encrypt "/Filter")) (version (pdf-get encrypt "/V"))
                                            (revision (pdf-get encrypt "/R")))
                                        (remove nil (list (name-text filter)
                                                          (and version (format nil "version ~a" version))
                                                          (and revision (format nil "revision ~a" revision)))))
                                      (let ((p (pdf-get encrypt "/P"))) (and (integerp p) (permission-words p))))
                              :rule "A trailer with /Encrypt names how the file's strings and streams are encrypted."
                              :revision (revision-index r)
                              :evidence (list (format nil "/Encrypt in the trailer at ~a"
                                                      (offset-words (or (revision-trailer-at r) 0)))))
                       out))))
    out))

(defun check-unended-streams (pdf)
  "A %%EOF lying within a stream whose end the file does not confirm: worth a
look, as a stream left open can hide a save from a reader that takes it
whole, or a save can be cut into the middle of a stream."
  (loop for (eof . number) in (getf (pdf-cache pdf) :eofs-in-unended-streams)
        for revision = (revision-of-offset pdf eof)
        collect (found :look (format nil "A %%EOF at ~a lies within the stream of object ~d, whose end the file ~
                                          does not confirm: the save it ends is read as a save, but a reader taking ~
                                          the stream to its endstream would not see it."
                                     (offset-words eof) number)
                       :rule "A stream's /Length reaches its endstream; one that does not leaves where it ends unknown."
                       :revision (and revision (revision-index revision))
                       :evidence (list (format nil "%%EOF at ~a, within object ~d's stream"
                                               (offset-words eof) number)))))

(defun check-lying-streams (pdf)
  "A stream whose /Length reaches an endstream, so that its end looks
confirmed, while a cross-reference section of the file itself, or the
%%EOF ending its save, lies within it (PDF-EOF-LINES): a strong sign, as
the length was written to hide a save from a reader that takes the stream
whole."
  (loop for (at . number) in (getf (pdf-cache pdf) :streams-lying)
        for revision = (revision-of-offset pdf at)
        collect (found :strong (format nil "The stream of object ~d runs, by its /Length, over ~a, where a save of ~
                                            the file itself is: a length written to hide that save from a reader ~
                                            taking the stream whole."
                                       number (offset-words at))
                       :rule (concatenate 'string
                                          "A stream's /Length ends it; a save of the file, one its trailers name "
                                          "or whose startxref and entries name the file's own places, lies "
                                          "outside every stream.")
                       :revision (and revision (revision-index revision))
                       :evidence (list (format nil "~a, within object ~d's stream" (offset-words at) number)))))

(defparameter *most-inferred-saves* 5
  "The most saves inferred within streams (CHECK-SAVE-SIGNS) read and set
beside the save they lie in, for one PDF.")

(defun inferred-save-changes (pdf number eof)
  "The pages that read otherwise in the save inferred within the stream of
object NUMBER of PDF, its octets up to the %%EOF at EOF read as a PDF of
their own, than in the save of PDF holding them: findings worth a look,
never more, as nothing of the file names that save. What reading it decodes
and runs is counted against PDF's own limits (SPENT-COUNTS)."
  (let* ((start (spent-counts pdf))
         (earlier (read-pdf (subseq (pdf-octets pdf) 0 (+ eof 5)) :name (pdf-name pdf) :spent start)))
    (unwind-protect
         (let* ((before (last-revision earlier))
                (revision (or (revision-of-offset pdf eof) (last-revision pdf)))
                (old-pages (pages-of earlier before)))
           (loop for page in (pages-of pdf revision) for k from 0
                 for old-rest = old-pages then (rest old-rest)
                 for old = (first old-rest)
                 for old-marks = (if old (marks-of earlier before old) #())
                 for new-marks = (marks-of pdf revision page)
                 for text = (line-diff (text-lines old-marks) (text-lines new-marks))
                 when (or text (null old))
                   collect (found :look (format nil "Page ~d reads otherwise in ~a than in a save inferred within ~
                                                     the data of stream ~d (its octets up to the %%EOF at ~a): ~:d ~
                                                     line~:p of its text differ. That earlier save is inferred from ~
                                                     octets the stream's /Length covers; nothing of the file names it."
                                                  (1+ k) (revision-name revision) number (offset-words eof)
                                                  (length text))
                                  :rule (concatenate 'string
                                                     "A save hidden within a stream is read as the octets up to "
                                                     "its %%EOF, and its pages are set beside the save that holds it.")
                                  :revision (revision-index revision) :page (1+ k)
                                  :details (loop for (kind line) in text repeat 12
                                                 collect (format nil "~:[-~;+~] ~a" (eq kind :added)
                                                                 (shorten-string line 100 :one-line t))))))
      (add-spent-counts pdf earlier start))))

(defun check-save-signs (pdf)
  "Streams, no file kept within the PDF, whose data holds a %%EOF or object
headers: worth a look, as a save may be hidden in them; the save inferred
up to that %%EOF set beside the save holding it (INFERRED-SAVE-CHANGES)."
  (loop for (number . eof) in (getf (pdf-cache pdf) :streams-with-save-signs)
        for k from 0
        append (cons (found :look (format nil "~:[Object headers lie~;%%EOF and object headers lie~] within the data ~
                                               of stream ~d, which is no embedded file: a save may be hidden in it."
                                          eof number)
                            :rule (concatenate 'string "Only a file kept within a PDF holds a %%EOF or object headers "
                                               "within a stream's data.")
                            :evidence (and eof (list (format nil "%%EOF at ~a, within object ~d's stream"
                                                             (offset-words eof) number))))
                     (and eof (< k *most-inferred-saves*)
                          (let ((failed '()))
                            (guarding-item (failed "the save inferred within stream ~d" number)
                              (inferred-save-changes pdf number eof)))))))
