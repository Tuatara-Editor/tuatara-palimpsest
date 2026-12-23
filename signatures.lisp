;;;; signatures.lisp --- A PDF's signatures and what was changed after them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:palimpsest)

;;; Signatures

(defun signatures (pdf revision)
  "The signatures REVISION holds, each (NUMBER DICT FIELD-NAME): every
dictionary with a /ByteRange among its objects."
  (let ((found '()) (fields :unread))
    (dolist (n (live-numbers pdf revision))
      (let* ((object (revision-object pdf revision n)) (value (and object (pdf-indirect-get object :value))))
        (when (and (pdf-dictionary-p value) (listp (pdf-get value "/ByteRange")) (pdf-get value "/ByteRange"))
          (when (eq fields :unread) (setf fields (form-fields pdf revision)))
          (push (list n value (let ((field (find n fields :key (lambda (f) (pdf-ref-p (pdf-get (third f) "/V"))))))
                                (and field (first field))))
                found))))
    (nreverse found)))

(defstruct (save-reach (:copier nil) (:predicate nil))
  "What decides the kind of a change to an object of a save, hash tables of
object numbers: DRAWN, those some page draws with (DRAWN-NUMBERS); TREE, the
pages and the nodes of the page tree; SECURITY, those the catalogue's /DSS
leads to, the signatures' validation data; ACTING, those that say which layers
show and what the document does by itself (*ACTING-KEYS*). METADATA is a list,
the numbers of its document information and XMP metadata, and ROOT the number
of its catalogue."
  drawn tree security acting metadata root)

(defparameter *acting-keys* '("/OCProperties" "/OpenAction" "/AA")
  "The keys of the catalogue that say which layers show and what the document
does by itself; the scripts its /Names list under /JavaScript run too.")

(defun reach-of-save (pdf revision)
  "The SAVE-REACH of REVISION of PDF, worked out once for it."
  (kept-for-pdf (pdf :save-reach revision)
    (let ((root (catalogue pdf revision)) (tree (make-hash-table)))
      (dolist (page (pages-of pdf revision))
        (when (page-number page) (setf (gethash (page-number page) tree) t))
        (dolist (n (page-ancestors page)) (setf (gethash n tree) t)))
      (flet ((led-to (&rest values)
               ;; a page or a field an action goes to or hides is no part of it
               (reachable pdf revision :from values :skip '("/Parent" "/P" "/T" "/Fields" "/Annotation" "/AN" "/SD")
                                       :stop (lambda (n) (gethash n tree)))))
        (make-save-reach :drawn (drawn-numbers pdf revision)
                         :tree tree
                         :security (reachable pdf revision :from (list (pdf-get root "/DSS")))
                         :acting (apply #'led-to (pdf-get (dref pdf revision root "/Names") "/JavaScript")
                                        (mapcar (lambda (key) (pdf-get root key)) *acting-keys*))
                         :metadata (remove nil (list (pdf-ref-p (pdf-get (revision-trailer revision) "/Info"))
                                                     (pdf-ref-p (pdf-get root "/Metadata"))))
                         :root (pdf-ref-p (pdf-get (revision-trailer revision) "/Root")))))))

(defparameter *page-boxes* '("/MediaBox" "/CropBox" "/BleedBox" "/TrimBox" "/ArtBox")
  "The keys of a page's boxes, the rectangles that bound what it shows.")

(defparameter *box-tolerance* 1/100
  "How far, in points, a number of a page's boxes (*PAGE-BOXES*) may move in
a later save and the page still count as unchanged: a hundredth of a point,
under a sixth of a pixel at 1,200 dots an inch, so that no change a reader
could see fits under it. A program that writes the page again with its
numbers rounded to single precision, as MuPDF writes 595.303937007874 as
595.30398, stays well within it.")

(defun pdf-values-alike-p (a b &optional (tolerance 0))
  "True when A and B, values as read, are the same: dictionaries with the
same keys in any order and alike values, arrays item by item, numbers no
further apart than TOLERANCE, anything else EQUAL. Takes time in
proportion to the values."
  (cond ((and (numberp a) (numberp b)) (<= (abs (- a b)) tolerance))
        ((and (pdf-dictionary-p a) (pdf-dictionary-p b)) (dictionaries-alike-p a b '() tolerance))
        ((and (consp a) (consp b) (not (pdf-ref-p a)) (not (pdf-ref-p b)))
         (and (= (length a) (length b)) (every (lambda (x y) (pdf-values-alike-p x y tolerance)) a b)))
        (t (equal a b))))

(defun dictionaries-alike-p (old new ignored &optional (tolerance 0))
  "True when OLD and NEW, dictionaries, hold the same keys, in any order,
with alike values (PDF-VALUES-ALIKE-P, numbers within TOLERANCE), leaving
out the keys IGNORED: a program writing a dictionary again may order its
keys anew. A page's boxes (*PAGE-BOXES*) are alike within *BOX-TOLERANCE*."
  (flet ((kept (d) (remove-if (lambda (p) (member (car p) ignored :test #'string=)) d)))
    (let ((a (kept old)) (b (kept new)))
      (and (= (length a) (length b))
           (every (lambda (pair)
                    (let ((other (assoc (car pair) b :test #'string=)))
                      (and other
                           (pdf-values-alike-p (cdr pair) (cdr other)
                                               (if (member (car pair) *page-boxes* :test #'string=)
                                                   (max tolerance *box-tolerance*)
                                                   tolerance)))))
                  a)))))

(defparameter *filled-field-keys* '("/V" "/AP" "/AS" "/MK")
  "The keys of a form field that filling it in, or signing it, changes: its
value, its appearance, its appearance state and the look of its widget.")

(defun annotation-drawn-numbers (pdf revision)
  "The numbers of the objects the annotations on REVISION's pages draw with,
form fields' widgets left out: what their appearances (/AP) lead to, as a
hash table. A note's appearance written again shows otherwise though no
page draws with it. Kept for the revision."
  (kept-for-pdf (pdf :annotation-drawn revision)
    (let ((seen (make-hash-table)))
      (dolist (page (pages-of pdf revision) seen)
        (dolist (annotation (page-annots page))
          (let ((dict (deref pdf revision annotation)))
            (when (and (pdf-dictionary-p dict) (pdf-get dict "/AP") (not (name-p (pdf-get dict "/Subtype") "/Widget")))
              (reachable pdf revision :from (list (pdf-get dict "/AP")) :skip '("/Parent" "/P") :seen seen))))))))

(defparameter *first-appearance-keys* '("/AP" "/M" "/NM" "/F" "/Border")
  "The keys of a note a reader may add or change when it writes the note's
first appearance on saving: the appearance, the date it was changed, its
name, its flags and its border.")

(defun icon-rect-p (old new)
  "True when NEW, a /Text note's /Rect, is the icon box MuPDF writes for OLD,
its /Rect before, when it draws the note's icon: a square at OLD's top left
corner, as wide as OLD's smaller side but no less than 10 and no more than
20 points (pdf_write_icon_appearance, MuPDF 1.28), give or take
*BOX-TOLERANCE*."
  (let ((old (pdf-array-items old)) (new (pdf-array-items new)))
    (when (and (= (length old) 4) (= (length new) 4) (every #'realp old) (every #'realp new))
      (destructuring-bind (x0 y0 x1 y1) old
        (let* ((side (max 10 (min 20 (abs (- y1 y0)) (abs (- x1 x0)))))
               (left (min x0 x1)) (top (max y0 y1)))
          (every (lambda (a b) (<= (abs (- a b)) *box-tolerance*))
                 new (list left (- top side) (+ left side) top)))))))

(defun first-appearance-numbers (pdf before after)
  "The notes on AFTER's pages that AFTER, a later save of PDF, gives an
appearance (/AP) where BEFORE, the save before it, had them with none and
otherwise as they are but for *FIRST-APPEARANCE-KEYS*, and a /Text note's
/Rect made its icon box (ICON-RECT-P), as a reader writes one on saving,
never a note hidden in BEFORE (HIDDEN-FLAGS-P) and shown in AFTER; and
the objects it added that those appearances draw with. A hash table from
each number to that of its note. Kept for the save."
  (kept-for-pdf (pdf :first-appearance after)
    (let ((found (make-hash-table)))
      (dolist (page (pages-of pdf after) found)
        (dolist (annotation (page-annots page))
          (let* ((note (pdf-ref-p annotation))
                 (new (deref pdf after annotation))
                 (old (and note (deref pdf before annotation))))
            (when (and note (pdf-dictionary-p old) (pdf-dictionary-p new)
                       (null (pdf-get old "/AP")) (pdf-get new "/AP")
                       (not (name-p (pdf-get new "/Subtype") "/Widget"))
                       (dictionaries-alike-p old new (cons "/Rect" *first-appearance-keys*))
                       ;; a note hidden when certified and shown now is a change to what the page shows
                       (not (and (hidden-flags-p (annotation-flags pdf before old))
                                 (not (hidden-flags-p (annotation-flags pdf after new)))))
                       (or (pdf-values-alike-p (pdf-get old "/Rect") (pdf-get new "/Rect") *box-tolerance*)
                           (and (name-p (pdf-get new "/Subtype") "/Text")
                                (icon-rect-p (pdf-get old "/Rect") (pdf-get new "/Rect")))))
              (setf (gethash note found) note)
              (maphash (lambda (n value)
                         (declare (ignore value))
                         (unless (revision-object pdf before n) (setf (gethash n found) note)))
                       (reachable pdf after :from (list (pdf-get new "/AP")) :skip '("/Parent" "/P"))))))))))

(defparameter *packing-keys* '("/Length" "/Filter" "/DecodeParms" "/DL")
  "The keys of a stream that say how its data is packed: a program writing the
stream again may pack the same data otherwise.")

(defparameter *unread-font-keys* '("/Name")
  "The keys of a font no reader uses: /Name, which PDF 1.0 asked for and
later readers pass over.")

(defun same-meaning-p (pdf before after number)
  "True when the object NUMBER means in AFTER, a later save of PDF, what it
meant in BEFORE: its values alike (PDF-VALUES-ALIKE-P, keys in any order),
how a stream is packed (*PACKING-KEYS*) and a font's unread keys
\(*UNREAD-FONT-KEYS*) left out, and a stream's data the same once decoded.
A picture, whose data is kept packed, means the same only when it is packed
the same way and its octets are the same. Takes time in proportion to the
object and its decoded data."
  (let ((old (revision-object pdf before number)) (new (revision-object pdf after number)))
    (when (and old new (eq (not (pdf-indirect-get old :stream-start)) (not (pdf-indirect-get new :stream-start))))
      (let ((a (pdf-indirect-get old :value)) (b (pdf-indirect-get new :value))
            (stream (pdf-indirect-get new :stream-start)))
        (and (if (and (pdf-dictionary-p a) (pdf-dictionary-p b))
                 (dictionaries-alike-p a b (append (and stream *packing-keys*)
                                                   (and (name-p (pdf-get b "/Type") "/Font") *unread-font-keys*)))
                 (pdf-values-alike-p a b))
             (or (not stream)
                 (multiple-value-bind (x why-x) (stream-data pdf old)
                   (multiple-value-bind (y why-y) (stream-data pdf new)
                     (and x y (equalp x y)
                          (or (and (null why-x) (null why-y))
                              (and (equal why-x why-y)
                                   (every (lambda (key) (pdf-values-alike-p (pdf-get a key) (pdf-get b key)))
                                          '("/Filter" "/DecodeParms")))))))))))))

(defun acting-keys-changed (pdf before after)
  "Those of *ACTING-KEYS* whose values the catalogue of AFTER, a later save of
PDF, gives otherwise than BEFORE's, in their order."
  (let ((old (deref pdf before (catalogue pdf before))) (new (deref pdf after (catalogue pdf after))))
    (remove-if (lambda (key) (pdf-values-alike-p (pdf-get old key) (pdf-get new key))) *acting-keys*)))

(defparameter *destination-fits* '("/XYZ" "/Fit" "/FitH" "/FitV" "/FitR" "/FitB" "/FitBH" "/FitBV")
  "The names that say how a destination shows its page: at a point and zoom,
or fitted to the window by its width, height or a rectangle.")

(defun destination-p (value)
  "True when VALUE is a destination written out: a page, by reference or
number, and how it is shown (*DESTINATION-FITS*), as [3 0 R /Fit]."
  (and (consp value) (not (pdf-ref-p value)) (not (pdf-dictionary-p value))
       (or (pdf-ref-p (first value)) (integerp (first value)))
       (member (second value) *destination-fits* :test #'equal)))

(defun view-action-p (pdf revision value)
  "True when VALUE, a reference followed in REVISION of PDF, does no more than
show a place on opening: none, a destination (DESTINATION-P), a destination's
name, or a go-to action (/GoTo) to one with no key but /Type, /S and /D,
so nothing that runs after it (/Next) or on events (/AA), nor a script."
  (let ((value (deref pdf revision value)))
    (or (null value) (destination-p value) (stringp value) (vectorp value)
        (and (pdf-dictionary-p value) (name-p (pdf-get value "/S") "/GoTo")
             (every (lambda (pair) (member (car pair) '("/Type" "/S" "/D") :test #'string=)) value)
             (let ((to (deref pdf revision (pdf-get value "/D"))))
               (or (destination-p to) (stringp to) (vectorp to)))))))

(defun acting-annotation-p (pdf before after number)
  "True when the object NUMBER, changed from BEFORE to AFTER, saves of PDF,
is an annotation or a page that brings in an annotation which acts: one
whose action (/A) does more than show a place (VIEW-ACTION-P), as a script,
a program opened or data sent do, or that has actions on events (/AA). An
annotation the page held before, the same object or, written in the page
itself, alike, is not brought in, though it was filled in or changed."
  (let* ((new (deref pdf after (list :ref number 0))) (old (deref pdf before (list :ref number 0)))
         (annotations (if (pdf-get new "/Annots")
                          (let ((was (let ((list (dref pdf before old "/Annots"))) (and (listp list) list))))
                            (mapcar (lambda (a) (deref pdf after a))
                                    (remove-if (lambda (a)
                                                 (if (pdf-ref-p a)
                                                     (member (pdf-ref-p a) was :key #'pdf-ref-p)
                                                     (member a was :test #'pdf-values-alike-p)))
                                               (let ((list (dref pdf after new "/Annots"))) (and (listp list) list)))))
                          (list new))))
    (some (lambda (a)
            (and (pdf-dictionary-p a)
                 (or (pdf-get a "/AA") (not (view-action-p pdf after (pdf-get a "/A"))))
                 (not (and (pdf-dictionary-p old) (not (pdf-get new "/Annots"))
                           (pdf-values-alike-p (pdf-get old "/A") (pdf-get a "/A"))
                           (pdf-values-alike-p (pdf-get old "/AA") (pdf-get a "/AA"))))))
          annotations)))

(defun change-kind (pdf before after number)
  "What a change to the object NUMBER from BEFORE to AFTER is: :annotation,
:form (a form field, its widget merged with it too, filled: only its value
and appearance changed, *FILLED-FIELD-KEYS*), :signature (a signature, or a
signature field added), :time-stamp (a document time stamp, or the field
added for one), :security (the signatures' validation data, the catalogue's
/DSS and what it leads to), :metadata (the document information or the XMP
metadata), :first-appearance (a note given an appearance it had none of, and
what that draws with, FIRST-APPEARANCE-NUMBERS), :unseen (drawn by no page
and no annotation: a field's appearance, its font or picture, say),
:rewritten (something a page draws with, or the document does by itself,
written again meaning the same, SAME-MEANING-P), :view (the place shown
on opening changed and nothing else, a go-to action or a destination before
and after, VIEW-ACTION-P), :acting (the catalogue changed only in
*ACTING-KEYS*, or what they lead to: which layers show and what the
document does by itself), or :content (anything a page draws with,
whatever keys it is given, a page, the page tree or the catalogue changed
otherwise, which changes what the document shows). What an annotation's appearance draws with is an
annotation. A field added otherwise, or changed in more than its value and
appearance (moved, say), is an annotation. A page or the catalogue written
again with its keys in another order, or a page's boxes rounded within
*BOX-TOLERANCE*, is not changed by that."
  (let* ((new (deref pdf after (list :ref number 0))) (old (deref pdf before (list :ref number 0)))
         (subtype (pdf-get new "/Subtype")) (reach (reach-of-save pdf after))
         (drawn (gethash number (save-reach-drawn reach)))
         (type (cond ((eql number (save-reach-root reach)) "/Catalog")
                     ;; what a page draws with is no page for saying it is
                     ((and drawn (not (gethash number (save-reach-tree reach)))) "/Drawn")
                     (t (pdf-get new "/Type")))))
    (flet ((alike (ignored) (dictionaries-alike-p old new ignored)))
      (cond ((or (equal type "/Drawn")
                 (and (gethash number (save-reach-acting reach)) (not (gethash number (save-reach-tree reach)))
                      (not (eql number (save-reach-root reach)))))
             (cond ((same-meaning-p pdf before after number) :rewritten)
                   ((equal type "/Drawn") :content)
                   ((and (or (null old) (pdf-dictionary-p old) (destination-p old))
                         (or (pdf-dictionary-p new) (destination-p new))
                         (view-action-p pdf before old) (view-action-p pdf after new))
                    :view)
                   (t :acting)))
            ((name-p type "/DocTimeStamp") :time-stamp)
            ((or (name-p type "/Sig") (pdf-get new "/ByteRange")) :signature)
            ((or (name-p type "/DSS")
                 (pdf-get new "/VRI")
                 (pdf-get new "/Certs")
                 (pdf-get new "/OCSPs")
                 (pdf-get new "/CRLs")
                 (and (gethash number (save-reach-security reach)) (not drawn)))
             :security)
            ((gethash number (first-appearance-numbers pdf before after)) :first-appearance)
            ((and (or (name-p type "/Annot") (and (stringp subtype) (pdf-get new "/Rect")))
                  (not (pdf-get new "/FT")))
             :annotation)
            ((pdf-get new "/FT")
             (let ((stamp (and (name-p (pdf-get (deref pdf after (pdf-get new "/V")) "/Type") "/DocTimeStamp")
                               (unseen-widget-p pdf after new)))
                   (signature (name-p (pdf-get new "/FT") "/Sig")))
               (cond ((not (pdf-dictionary-p old)) (cond (stamp :time-stamp) (signature :signature) (t :annotation)))
                     ((alike *filled-field-keys*) (if stamp :time-stamp :form))
                     (t :annotation))))
            ((or (pdf-get new "/Fields") (and (pdf-get new "/T") (pdf-get new "/Kids"))) :form)
            ((and (pdf-dictionary-p old) (pdf-dictionary-p new) (name-p type "/Page") (alike '("/Annots")))
             :annotation)
            ((and (pdf-dictionary-p old) (pdf-dictionary-p new) (name-p type "/Catalog")
                  (alike '("/AcroForm" "/DSS" "/Extensions" "/Perms" "/Metadata")))
             (cond ((alike '("/DSS" "/Extensions")) :security)
                   ((alike '("/DSS" "/Extensions" "/Metadata")) :metadata)
                   (t :form)))
            ((and (pdf-dictionary-p old) (pdf-dictionary-p new) (name-p type "/Catalog") (alike *acting-keys*))
             (if (and (alike '("/OpenAction"))
                      (view-action-p pdf before (pdf-get old "/OpenAction"))
                      (view-action-p pdf after (pdf-get new "/OpenAction")))
                 :view
                 :acting))
            ((or drawn (name-p type "/Catalog") (name-p type "/Pages"))
             (if (same-meaning-p pdf before after number) :rewritten :content))
            ((gethash number (annotation-drawn-numbers pdf after)) :annotation)
            ((member number (save-reach-metadata reach)) :metadata)
            ((let ((roles (roles-of pdf after))) (search "annotation" (or (gethash number roles) ""))) :annotation)
            (t :unseen)))))

(defun freed-kind (pdf before number)
  "What freeing the object NUMBER, as BEFORE has it, changes: :content for what
a page draws with, a page, the page tree or what the document does by itself,
:signature, :annotation for an annotation, a form field or what an annotation
draws with; NIL when nothing showed it, as programs free what they no longer
use (CHANGE-KIND)."
  (let ((reach (reach-of-save pdf before)) (old (deref pdf before (list :ref number 0))))
    (cond ((or (eql number (save-reach-root reach))
               (some (lambda (table) (gethash number table))
                     (list (save-reach-drawn reach) (save-reach-tree reach) (save-reach-acting reach))))
           :content)
          ((or (name-p (pdf-get old "/Type") "/Sig") (pdf-get old "/ByteRange")) :signature)
          ((or (name-p (pdf-get old "/Type") "/Annot") (pdf-get old "/FT")
               (gethash number (annotation-drawn-numbers pdf before)))
           :annotation))))

(defun save-change-kinds (pdf revision)
  "What each object REVISION, a later save of PDF, adds, changes or frees is
to the document, as a list of (NUMBER . KIND) (CHANGE-KIND, FREED-KIND), worked
out once for the save."
  (kept-for-pdf (pdf :change-kinds revision)
    (let ((before (aref (pdf-revisions pdf) (1- (revision-index revision)))))
      (append (loop for n in (append (revision-changed revision) (revision-added revision))
                    collect (cons n (change-kind pdf before revision n)))
              (loop for n in (revision-freed revision)
                    for kind = (freed-kind pdf before n)
                    when kind collect (cons n kind))))))

(defun unseen-widget-p (pdf revision widget)
  "True when WIDGET, a field's widget dictionary as REVISION has it, shows
nothing: its /Rect of no area, or its flags (/F) hiding it, and no
appearance that draws, none or a normal appearance stream of white space
alone, as a document time stamp's field is written."
  (let* ((rect (pdf-array-items (dref pdf revision widget "/Rect")))
         (appearance (dref pdf revision widget "/AP"))
         (normal (and appearance (pdf-ref-p (pdf-get appearance "/N")))))
    (and (or (hidden-flags-p (annotation-flags pdf revision widget))
             (null rect)
             (and (= (length rect) 4) (every #'realp rect)
                  (or (= (first rect) (third rect)) (= (second rect) (fourth rect)))))
         (or (null appearance)
             (let* ((object (and normal (revision-object pdf revision normal)))
                    (data (and object (stream-prefix pdf object 4097))))
               (and data (< (length data) 4097) (every #'pdf-white-p data)))))))

(defun added-only-p (old new allowed)
  "True when the array NEW holds every item of the array OLD, and nothing
more but references to the objects numbered in ALLOWED."
  (let ((old (pdf-array-items old)) (new (pdf-array-items new)))
    (and (every (lambda (item) (member item new :test #'equal)) old)
         (every (lambda (item) (or (member item old :test #'equal) (member (pdf-ref-p item) allowed))) new))))

(defun time-stamp-carriers (pdf revision kinds)
  "KINDS, what each object REVISION of PDF changes is (SAVE-CHANGE-KINDS),
with the changes that only carry a document time stamp's field it adds
counted as :time-stamp: the catalogue changed in no more than its
validation data, extensions and form, the form changed in no more than its
signature flags and fields, the fields only added to by the stamp's; and a
page changed in no more than its annotations, the stamp's widget added to
them and nothing else. KINDS as they are when REVISION adds no time stamp."
  (if (not (find :time-stamp kinds :key #'cdr))
      kinds
      (let* ((before (aref (pdf-revisions pdf) (1- (revision-index revision))))
             (root (pdf-ref-p (pdf-get (revision-trailer revision) "/Root")))
             (stamps (loop for (n . kind) in kinds
                           when (and (eq kind :time-stamp) (pdf-get (deref pdf revision (list :ref n 0)) "/FT"))
                             collect n)))
        (labels ((form-p (old new)
                   ;; a form dictionary, written in the catalogue or as an object of its own
                   (and (pdf-dictionary-p old) (pdf-dictionary-p new)
                        (dictionaries-alike-p old new '("/Fields" "/SigFlags"))
                        (added-only-p (dref pdf before old "/Fields") (dref pdf revision new "/Fields") stamps)))
                 (carrier-p (n)
                   (let ((old (deref pdf before (list :ref n 0))) (new (deref pdf revision (list :ref n 0))))
                     (and (pdf-dictionary-p old) (pdf-dictionary-p new)
                          (cond ((eql n root)
                                 (and (dictionaries-alike-p old new '("/AcroForm" "/DSS" "/Extensions"))
                                      (let ((old-form (pdf-get old "/AcroForm")) (new-form (pdf-get new "/AcroForm")))
                                        (if (and (pdf-ref-p old-form) (equal old-form new-form))
                                            t
                                            (form-p (deref pdf before old-form) (deref pdf revision new-form))))))
                                ((pdf-get new "/Fields") (form-p old new))
                                ((name-p (pdf-get new "/Type") "/Page")
                                 (and (dictionaries-alike-p old new '("/Annots"))
                                      (added-only-p (dref pdf before old "/Annots") (dref pdf revision new "/Annots")
                                                    stamps))))))))
          (mapcar (lambda (change)
                    (if (and (member (cdr change) '(:form :annotation)) (carrier-p (car change)))
                        (cons (car change) :time-stamp)
                        change))
                  kinds)))))

(defun string-octets-as-read (text)
  "The octets of TEXT, a PDF string read as one octet a character, a character for each octet."
  (map 'octets (lambda (c) (logand 255 (char-code c))) text))

(defun ends-save-p (octets eof save-end end)
  "True when END lies from EOF, where a save's %%EOF stands in OCTETS, to the
end of its %%EOF line (SAVE-END) or of the white space after it, which
signing programs may sign too."
  (and (<= (+ eof 5) end)
       (<= end (or (position-if-not #'pdf-white-p octets :start (min save-end (length octets))) (length octets)))))

(defun signed-revision (pdf end)
  "The save of PDF a signature whose signed octets end at END covers to its
end (ENDS-SAVE-P). NIL when no save ends there."
  (let ((octets (pdf-octets pdf)))
    (find-if (lambda (r) (ends-save-p octets (revision-eof r) (revision-end r) end)) (pdf-revisions pdf))))

(defun folded-save-end-p (pdf end)
  "True when END ends one of the saves of PDF read into the last one kept,
past *palimpsest-most-revisions* (ENDS-SAVE-P): a signature ending there
covers a save of its own, which was not taken apart."
  (let ((octets (pdf-octets pdf)))
    (some (lambda (e) (ends-save-p octets (car e) (cdr e) end)) (getf (pdf-cache pdf) :folded-ends))))

(defun signed-gap-p (octets range base)
  "How RANGE, a signature's /ByteRange of four numbers counted from BASE in
OCTETS, leaves out its own /Contents, when it begins at BASE and leaves out
one <...> string and nothing more: :BRACKETS when it leaves out the string
with its brackets, :DIGITS when it leaves out only what lies between them,
as some signing programs do. NIL when it leaves out anything else. Takes
time in proportion to the gap."
  (destructuring-bind (from gap after length) range
    (declare (ignore length))
    (let ((start (+ base gap)) (end (+ base after)) (n (length octets)))
      (when (and (zerop from) (<= 0 gap) (< gap after) (< end n))
        (cond ((and (= (aref octets start) 60) (= (aref octets (1- end)) 62)
                    (not (position 62 octets :start start :end (1- end))))
               :brackets)
              ((and (plusp start) (= (aref octets (1- start)) 60) (= (aref octets end) 62)
                    (not (position 62 octets :start start :end end)))
               :digits))))))

(defun signed-base (pdf range)
  "Where the offsets of RANGE, a signature's /ByteRange of four integers,
count from in PDF: 0, the file's first octet, or the PDF's header when
octets come before it, as signing programs differ there. The one under
which the range both leaves out only its /Contents and ends where a save
ends, else the one under which it ends where a save ends, else 0."
  (let* ((octets (pdf-octets pdf)) (end (+ (third range) (fourth range)))
         (bases (remove-duplicates (list 0 (pdf-base pdf)))))
    (flet ((ends-p (b) (or (signed-revision pdf (+ b end)) (folded-save-end-p pdf (+ b end)))))
      (or (find-if (lambda (b) (and (signed-gap-p octets range b) (ends-p b))) bases)
          (find-if #'ends-p bases)
          0))))

(defun permitted-rights-p (pdf revision number field)
  "True when the signature in the object NUMBER of REVISION is the document's
usage rights signature as a form's publisher writes one: the value of /UR3
or /UR in the catalogue's /Perms, and of no form field (FIELD, the name of
the field holding it, is NIL). A signature that only says of itself that
it is usage rights is not one."
  (let ((perms (dref pdf revision (catalogue pdf revision) "/Perms")))
    (and (null field) (pdf-dictionary-p perms)
         (or (eql (pdf-ref-p (pdf-get perms "/UR3")) number) (eql (pdf-ref-p (pdf-get perms "/UR")) number)))))

(defun signed-ranges (octets range base)
  "The two runs of OCTETS, each (START . END), that RANGE, a signature's /ByteRange of four integers counted from
BASE, covers; NIL when they do not all lie within OCTETS. OCTETS-SHA256 and OCTETS-MD5 sum them one after the other
\(:RANGES), so nothing is copied."
  (destructuring-bind (from size at more) range
    (let ((first (+ base from)) (second (+ base at)) (n (length octets)))
      (when (and (<= 0 first) (<= 0 size) (<= (+ first size) n) (<= 0 second) (<= 0 more) (<= (+ second more) n))
        (list (cons first (+ first size)) (cons second (+ second more)))))))

(defparameter *line-end-points-most* 10000
  "The most places, objects and cross-reference sections, LINE-ENDS-CHANGED
sets against where the file says they are.")

(defun line-ends-changed (pdf &optional more)
  "How the line ends of PDF were changed after it was written, told by its
objects and cross-reference sections lying off from where its sections and
startxrefs say: :LF-TO-CRLF when each lies later, a carriage return put
before each bare line feed (sed 's/$/\\r/', unix2dos), so that the octets
between two places hold at least as many carriage return and line feed
pairs as the amount grows by, and bare line feeds are few; :CRLF-TO-LF when
each lies earlier, the carriage return of each pair taken out (tr -d '\\r',
dos2unix), so that they hold at least as many bare line feeds, and pairs are
few. A place an octet off is a careless writer's, no change; the counts
allow an octet more for white space read so. The amount must grow through
the file, or else the cross-reference entries' own line ends show the
change (ENTRY-LINE-ENDS-CHANGED) and MORE, places each (WHERE . NAMED), the
end of a signature's save and where its /ByteRange ends, agree. A second
value true when an amount grew where too few line feeds lie for it: octets
put in or cut, never line ends. A third value, the way, when places lie off
by an amount the line feeds allow but nothing more shows line ends changed:
they may have been, or octets put in or cut there. Reads the file once, up
to its last place, and at most *LINE-END-POINTS-MOST* places."
  (let* ((octets (pdf-octets pdf))
         (points (let ((found '()) (count 0))
                   ;; where a place really begins: a section or object read from white space before it begins
                   ;; after that white space, which line ends changed before it lengthen or shorten
                   (flet ((begins (at) (or (position-if-not #'pdf-white-p octets :start (min (max at 0)
                                                                                               (length octets)))
                                           at)))
                     (loop for r across (pdf-revisions pdf)
                           do (when (and (integerp (revision-startxref r)) (integerp (revision-xref-at r)))
                                (push (cons (begins (revision-xref-at r)) (revision-startxref r)) found))
                              (maphash (lambda (n entry)
                                         (when (and (eq (entry-kind entry) :used) (< count *line-end-points-most*))
                                           (let ((object (revision-object pdf r n)))
                                             (when (and object (not (pdf-indirect-get object :packed-in)))
                                               (incf count)
                                               (push (cons (begins (pdf-indirect-get object :at)) (entry-place entry))
                                                     found)))))
                                       (revision-entries r))))
                   (sort (remove-duplicates found :test #'equal) #'< :key #'car)))
         (from 0) (bare 0) (pairs 0) (bare-since 0) (pairs-since 0) (before 0) (low nil) (high 0) (way nil))
    (labels ((count-to (at)
               (let ((end (min (max at 0) (length octets))))
                 (loop for i from (min from end) below end
                       when (= (aref octets i) 10)
                         do (if (and (plusp i) (= (aref octets (1- i)) 13))
                                (progn (incf pairs) (incf pairs-since))
                                (progn (incf bare) (incf bare-since))))
                 (setf from (max from end))))
             (judge (at named)
               ;; the way of the change at this place, or :no; :bound when the amount grew past the line feeds
               (let* ((delta (- at named)) (amount (abs delta)))
                 (cond ((<= amount 1) way)
                       ((and (plusp delta) (<= delta (+ pairs 2)) (<= (* 10 bare) pairs))
                        (if (<= (- amount before) (1+ pairs-since)) :lf-to-crlf :bound))
                       ((and (minusp delta) (<= amount (+ bare 2)) (<= (* 10 pairs) bare))
                        (if (<= (- amount before) (1+ bare-since)) :crlf-to-lf :bound))
                       (t :no)))))
      (loop for (at . named) in points
            do (count-to at)
               (let* ((amount (abs (- at named))) (this (judge at named)))
                 (cond ((eq this :bound) (return-from line-ends-changed (values nil t)))
                       ((<= amount 1))
                       ;; one way throughout, and the amount never going back but for the two octets of a line
                       ;; end read as an object's white space
                       ((and (member this '(:lf-to-crlf :crlf-to-lf)) (member way (list nil this))
                             (<= (- high 2) amount))
                        (setf way this high (max high amount) low (min (or low amount) amount)))
                       (t (return-from line-ends-changed nil)))
                 ;; the line feeds between this place and the next bound how far the amount may grow
                 (setf before amount bare-since 0 pairs-since 0)))
      (cond ((null way) nil)
            ((or (>= (- high low) 2)
                 (and (eql (entry-line-ends-changed pdf) way)
                      (every (lambda (place)
                               (count-to (car place))
                               (let ((this (judge (car place) (cdr place))))
                                 (setf before (abs (- (car place) (cdr place))) bare-since 0 pairs-since 0)
                                 (or (eql this way) (<= (abs (- (car place) (cdr place))) 1))))
                             (sort (copy-list more) #'< :key #'car))))
             way)
            ;; places off by an amount the line feeds allow, but nothing more to show line ends changed
            (t (values nil nil way))))))

(defun entry-line-ends-changed (pdf)
  "How the line ends of PDF's cross-reference tables were changed after they
were written, told by the length of their entries, which the standard fixes
at 20 octets with a two-octet line end, up to its line feed: :CRLF-TO-LF
when some table's entries are all 19 octets, a carriage return taken out,
and none 21; :LF-TO-CRLF when some table's are all 21, one put in, and none
19. A table of 20 octets an entry may stand beside either, as its line ends
were already of the kind made. NIL otherwise. The second value is where the entries of
that length begin, each an octet lost or gained. Reads at most
*LINE-END-POINTS-MOST* entries."
  (let ((octets (pdf-octets pdf)) (tables '()) (starts '()) (count 0))
    (flet ((entry-at-p (at)
             (and (<= (+ at 18) (length octets))
                  (loop for i from at below (+ at 10) always (octet-digit-p (aref octets i)))
                  (= (aref octets (+ at 10)) 32)
                  (loop for i from (+ at 11) below (+ at 16) always (octet-digit-p (aref octets i)))
                  (= (aref octets (+ at 16)) 32)
                  (member (aref octets (+ at 17)) '(102 110)))))
      (loop for r across (pdf-revisions pdf)
            for at = (revision-xref-at r)
            when (and (eq (revision-xref-kind r) :table) (integerp at) (< -1 at (length octets)))
              do (let ((entry (loop for i from at below (min (length octets) (+ at 64))
                                    thereis (and (entry-at-p i) i)))
                       (lengths '()))
                   ;; each entry's length to the end of its line feed; the next entry may follow a subsection's
                   ;; first number and count
                   (loop while (and entry (< count *line-end-points-most*))
                         do (let ((feed (position 10 octets :start (+ entry 18)
                                                            :end (min (length octets) (+ entry 21)))))
                              (unless feed (return))
                              (incf count)
                              (push (- (1+ feed) entry) lengths)
                              (push (cons entry (- (1+ feed) entry)) starts)
                              (setf entry (loop for i from (1+ feed) below (min (length octets) (+ feed 32))
                                                thereis (and (entry-at-p i) i)))))
                   (when lengths (push (remove-duplicates lengths) tables)))))
    (flet ((some-table (n) (find (list n) tables :test #'equal))
           (any (n) (some (lambda (table) (member n table)) tables)))
      (flet ((answer (way n) (values way (loop for (at . length) in starts when (= length n) collect at))))
        (cond ((and (some-table 19) (not (any 21))) (answer :crlf-to-lf 19))
              ((and (some-table 21) (not (any 19))) (answer :lf-to-crlf 21)))))))

(defun signature-moved-p (pdf revision number range base)
  "True when the signature in object NUMBER was moved whole since its
/ByteRange RANGE, counted from BASE, was made, as a program writing the file
again moves it: the object kept in an object stream; or its /Contents string,
as the cross-reference of REVISION places it, as long as the gap the range
leaves out (or two octets longer, for a gap of only its digits) and lying
elsewhere. A forger editing the range in place changes the gap's length or
leaves the string where it was. A range that begins elsewhere than 0, or
whose gap is out of order, was not made by a signing program and is never
taken as moved."
  (destructuring-bind (from gap after length) range
    (declare (ignore length))
    (let ((object (and (zerop from) (<= 0 gap) (< gap after) (revision-object pdf revision number))))
      (and object
           (or (pdf-indirect-get object :packed-in)
               (multiple-value-bind (octets at value-end stream)
                   (dictionary-entry-place pdf revision number "/Contents")
                 (let* ((value (and octets (null stream) (position 60 octets :start (+ at 9) :end value-end)))
                        (longer (and value (- (- value-end value) (- after gap)))))
                   (and (member longer '(0 2))
                        (/= (- (+ base gap) value) (/ longer 2))))))))))

(defun xref-entries-exact-p (pdf revision)
  "True when every object REVISION's cross-reference lists in use, outside
object streams, lies at the very offset it gives, as a program writing the
whole file sets them; octets put in or cut by hand leave the entries after
them off. Looks at most at *LINE-END-POINTS-MOST* entries."
  (let ((count 0))
    (maphash (lambda (n entry)
               (when (and (eq (entry-kind entry) :used) (< count *line-end-points-most*))
                 (incf count)
                 (let ((object (revision-object pdf revision n)))
                   (unless (and object
                                (or (pdf-indirect-get object :packed-in)
                                    (eql (pdf-indirect-get object :at) (entry-place entry))))
                     (return-from xref-entries-exact-p nil)))))
             (revision-entries revision))
    t))

(defun rewrite-signs (pdf number range base stands written)
  "The signs in PDF that a program wrote the whole file again after the
signature in object NUMBER, whose /ByteRange RANGE counts from BASE, was
made, each in words, as two values. First those that show it: a
linearisation dictionary, which a program writes when it writes the file
anew for the web; a comment between its objects naming a program that
writes PDFs anew, MuPDF's header or qpdf's QDF form among them
\(FILE-COMMENTS); the line ends changed (LINE-ENDS-CHANGED); the signature
dictionary no longer where its range leaves out (SIGNATURE-MOVED-P), while
the save it was signed in no longer stands as a save of its own (STANDS
NIL) and every entry of the cross-reference of WRITTEN, the save that holds
the signature, lies on its object (XREF-ENTRIES-EXACT-P), as a whole writer
leaves a file, whatever saves were added after it. Then
those that only name a program: a producer that writes PDFs anew
\(PROGRAM-NAMES), which may have made the file before it was signed. Takes
time in proportion to the file."
  (flet ((rewriters (texts)
           (remove-if-not (lambda (tool) (or (fifth tool) (search "QDF" (second tool))))
                          (tools-in (format nil "~{~a~^ ~}" texts) :libraries t))))
    (values
     (append (and (linearisation pdf)
                  (list "it is linearised (prepared for the web), which a program does by writing the file anew"))
             (loop for tool in (rewriters (mapcar #'third (file-comments pdf)))
                   collect (format nil "a comment between its objects names ~a, ~a" (second tool) (fourth tool)))
             (multiple-value-bind (way bound maybe)
                 (line-ends-changed pdf (and written (list (cons (revision-end written)
                                                                 (+ base (third range) (fourth range))))))
               (declare (ignore bound))
               (case way
                 (:lf-to-crlf (list (concatenate 'string "every startxref lies short of its cross-reference section "
                                                 "by line feeds before it, as when a carriage return is put before "
                                                 "each")))
                 (:crlf-to-lf (list (concatenate 'string "every startxref lies past its cross-reference section by "
                                                 "line feeds before it, as when the carriage return before each is "
                                                 "taken out")))
                 (t (and maybe
                         (list (concatenate 'string "its objects lie off from where its cross-reference says by no "
                                            "more than the line feeds before them allow: line ends may have "
                                            "changed after it was signed, or octets were put in or cut"))))))
             (and (not stands)
                  (signature-moved-p pdf (last-revision pdf) number range base)
                  written
                  (xref-entries-exact-p pdf written)
                  (list (format nil "the signature dictionary, object ~d, no longer lies where its range leaves ~
                                     out" number))))
     (loop for tool in (rewriters (loop for (place nil text) in (program-names pdf)
                                        when (search "Producer" place) collect text))
           collect (format nil "its producer names ~a, ~a" (second tool) (fourth tool))))))

(defun rewritten-words (misfit signs)
  "Two sentences: that a signature's /ByteRange does not fit the file as a
change in place would leave it, MISFIT saying how; and that a program wrote
the file again whole after it was signed, SIGNS the signs of that, each in
words (REWRITE-SIGNS)."
  (format nil "Its /ByteRange does not fit this file as a change in place would leave it: ~a. The file was ~
               written again whole after it was signed, which moves every octet: ~{~a~^; ~}."
          misfit signs))

(defparameter *rewritten-rule*
  #.(concatenate 'string "A signature signs a digest of the octets its /ByteRange covers. Changed in place, those "
                 "octets keep their places, the range still fits the file, and they no longer sum to it; a program "
                 "that writes the file again whole moves every octet, and the range then fits nothing. Only the "
                 "first is a change made under the signature.")
  "The rule a finding of a signed file written again whole gives.")

(defun digest-finding (number revision octets signed contents subfilter range rights evidence steps
                       &key misfit rewritten signs)
  "The finding, of the save numbered REVISION from 0, of whether SIGNED, the
runs of OCTETS the signature in object NUMBER covers by its /ByteRange RANGE
\(SIGNED-RANGES), sum to the digest it signed, which CONTENTS, the octets of
its /Contents, and SUBFILTER, its /SubFilter, give (SIGNED-DIGEST), as two
values: the finding and :MET, :NOT-MET or NIL when it cannot be told.
Strong when they do not sum to it: the octets were changed under the
signature, its range fitting the file as a change in place leaves it, or
not, MISFIT then saying how. Worth a look instead when REWRITTEN, the file
showing it was written again whole, which SIGNS, the signs of it in words
\(REWRITE-SIGNS), names. For the record when they do, and
when it cannot be told: no digest can be read, or it is of an algorithm
palimpsest cannot sum. RIGHTS true for the usage rights signature the
catalogue names (PERMITTED-RIGHTS-P), whose digest not met is for the
record too, as usage rights vouch for nothing shown. EVIDENCE and STEPS are
the signature's own. Summing takes time in proportion to the octets."
  (multiple-value-bind (digest algorithm how)
      (if contents (signed-digest contents subfilter) (values nil "it has no /Contents string"))
    (let ((name (if (consp algorithm) (second algorithm) algorithm))
          (rule (concatenate 'string "A signature signs a digest of the octets its /ByteRange covers: the octets "
                                     "summed again give that digest, unless they were changed after signing."))
          (steps (append steps
                         (list (format nil "Join the octets from ~a for ~a and from ~a for ~a, and sum them by the ~
                                            algorithm the signature names." (first range) (second range)
                                            (third range) (fourth range))
                               (format nil "Read the CMS SignedData in /Contents (DER) and compare the sum with ~
                                            ~:[the digest it signs~;~:*~a~]." how)))))
      (cond ((null digest)
             (found :record (format nil "Whether the octets the signature in object ~d covers are those it signed ~
                                         is not checked: ~a." number algorithm)
                    :rule rule :revision revision :objects (list number) :evidence evidence :steps steps))
            ((not (and (consp algorithm) (third algorithm)))
             (found :record (format nil "The signature in object ~d signs a digest by ~a, which palimpsest does not ~
                                         sum: whether the octets it covers are those it signed is not checked."
                                    number name)
                    :rule rule :revision revision :objects (list number) :evidence evidence :steps steps))
            ((/= (length digest) (fourth algorithm))
             (found :record (format nil "Whether the octets the signature in object ~d covers are those it signed ~
                                         is not checked: the digest it holds is ~:d octets, and ~a gives ~d."
                                    number (length digest) name (fourth algorithm))
                    :rule rule :revision revision :objects (list number) :evidence evidence :steps steps))
            (t
             (let* ((sum (ecase (third algorithm)
                           (:sha256 (octets-sha256 octets :ranges signed))
                           (:md5 (octets-md5 octets :ranges signed))))
                    (held (octets-hex digest))
                    (lines (append evidence (list (format nil "The octets covered, summed by ~a: ~a" name sum)
                                                  (format nil "The digest signed, ~a: ~a" how held))))
                    (sums (format nil "they sum by ~a to ~a, and the digest it signed is ~a"
                                  name (subseq sum 0 16) (subseq held 0 (min 16 (length held))))))
               (cond ((string-equal sum held)
                      (values (found :record (format nil "The octets the signature in object ~d covers sum by ~a to ~
                                                          the digest written in it. The signature value itself is ~
                                                          not verified, so a digest written anew with a change ~
                                                          would not show; nor are its certificate, chain and trust ~
                                                          judged here."
                                                     number name)
                                     :rule rule :revision revision :objects (list number) :evidence lines
                                     :steps steps)
                              :met))
                     (rights
                      (values (found :record (format nil "The octets the usage rights signature in object ~d covers ~
                                                          do not sum by ~a to the digest its publisher signed: a ~
                                                          program wrote the file again after it was signed, as one ~
                                                          that saves a filled form does; usage rights vouch for ~
                                                          nothing shown." number name)
                                     :rule rule :revision revision :objects (list number) :evidence lines
                                     :steps steps)
                              :not-met))
                     (rewritten
                      (values (found :look (format nil "The octets the signature in object ~d covers are not those ~
                                                        it signed: ~a. ~a What was signed cannot be compared here; ~
                                                        ask for the file as it was signed."
                                                   number sums (rewritten-words misfit signs))
                                     :rule *rewritten-rule* :revision revision :objects (list number)
                                     :evidence lines :steps steps)
                              :not-met))
                     (t
                      (values (found :strong (format nil "The octets the signature in object ~d covers are not ~
                                                          those it signed: ~a. ~:[Its /ByteRange fits this file as ~
                                                          it did when it was signed, so they~;~:*Nothing shows the ~
                                                          file was written again, though its /ByteRange does not ~
                                                          fit it (~a): they~] were changed in place after signing."
                                                     number sums misfit)
                                     :rule rule :revision revision :objects (list number) :evidence lines
                                     :steps steps :method :signed-octets-changed)
                              :not-met)))))))))

(defun contents-moved-p (pdf revision number range base)
  "True when RANGE, the /ByteRange of the signature in object NUMBER counted
from BASE, leaves out other octets than those its /Contents string fills in
the file as REVISION has it, with its brackets or without them: the range
was worked out over another layout of the file. NIL when that cannot be
told, the dictionary kept in an object stream or its /Contents not found."
  (multiple-value-bind (octets at value-end stream) (dictionary-entry-place pdf revision number "/Contents")
    (when (and octets (null stream))
      (let ((value (position-if-not #'pdf-white-p octets :start (+ at 9) :end value-end)))
        ;; the string with its brackets, or what lies between them (SIGNED-GAP-P)
        (and value
             (let ((inside (- (+ base (second range)) value)))
               (not (and (member inside '(0 1)) (= (- value-end (+ base (third range))) inside)))))))))

(defun change-kind-words (pdf revision change)
  "What CHANGE, an object's (NUMBER . KIND) of REVISION of PDF
\(SAVE-CHANGE-KINDS), is, in words."
  (ecase (cdr change)
    (:annotation "annotations")
    (:form "form values")
    (:signature "signatures")
    (:time-stamp "document time stamps")
    (:security "validation data")
    (:metadata "metadata")
    (:first-appearance
     (format nil "an appearance written for the note in object ~d, which had none"
             (gethash (car change)
                      (first-appearance-numbers pdf (aref (pdf-revisions pdf) (1- (revision-index revision)))
                                                revision))))
    (:unseen "objects no page draws")
    (:rewritten "objects written again meaning the same")
    (:view "the place the document opens at or goes to")
    (:acting "what the document does by itself")))

(defun later-save-findings (pdf covered number rights permission)
  "What the saves of PDF after COVERED, the save the signature in object
NUMBER covers, change, as CHECK-SIGNATURES words it, newest first: judged
by the certification's permission PERMISSION (NIL for an approval), for
the record after a usage RIGHTS signature."
  (let ((out '()))
    (loop for k from (1+ (revision-index covered)) below (length (pdf-revisions pdf))
          do (let* ((r (aref (pdf-revisions pdf) k))
                    (kinds (time-stamp-carriers pdf r (save-change-kinds pdf r)))
                    (content (remove-if-not (lambda (kind) (member kind '(:content :acting))) kinds :key #'cdr))
                    (acting (and content (notany (lambda (change) (eq (cdr change) :content)) content)))
                    (annotations (remove :annotation kinds :key #'cdr :test-not #'eq))
                    (forms (remove-if-not (lambda (kind) (member kind '(:form :signature)))
                                          kinds :key #'cdr))
                    (allowed-annotations (or (null permission) (>= permission 3)))
                    (allowed-forms (or (null permission) (>= permission 2))))
               (flet ((holder (n)
                        ;; the save that holds object N: the one before, for one R frees
                        (if (member n (revision-freed r)) (aref (pdf-revisions pdf) (1- k)) r)))
                 (cond (content
                        (push (found (if rights :record :strong)
                                     (format nil "~@(~a~), after the ~:[~;usage rights ~]signature in ~
                                                  object ~d, changes ~:[what the document shows~*~;what the ~
                                                  document does by itself or which layers show~@[, its ~
                                                  catalogue's ~{~a~^, ~}~]~] ~
                                                  (object~p ~{~d~^, ~}): ~:[the signature does not vouch for ~
                                                  ~:[what is shown~;what it does~]~;usage rights let a reader's ~
                                                  program save a form filled in, and vouch for nothing it shows~]."
                                             (revision-name r)
                                             rights
                                             number
                                             acting
                                             (and acting
                                                  (acting-keys-changed pdf (aref (pdf-revisions pdf) (1- k)) r))
                                             (length content)
                                             (mapcar #'car content)
                                             rights
                                             acting)
                                     :rule (concatenate 'string "Saves after a signature may add "
                                                                "signatures, validation data, form "
                                                                "values and annotations as its "
                                                                "permissions allow; any other change "
                                                                "alters what was signed.")
                                     :revision k :objects (mapcar #'car content)
                                     :details (loop for (n) in content
                                                    repeat 20
                                                    collect (format nil "object ~d~:[~;, freed~]~@[, ~a~]"
                                                                    n
                                                                    (member n (revision-freed r))
                                                                    (role-words pdf (holder n) n)))
                                     :evidence (loop for (n) in content
                                                     repeat 10
                                                     append (object-evidence pdf (holder n) n))
                                     :method (unless rights :signature-bypassed))
                              out))
                       ((or (and annotations (not allowed-annotations))
                            (and forms (not allowed-forms)))
                        ;; annotations alone, which a viewer adds honestly, are worth a look but
                        ;; where the certification allows no changes at all (/P 1)
                        (let ((strong (or (and forms (not allowed-forms))
                                          (and annotations (eql permission 1))
                                          ;; an annotation that runs a script or the like is no note
                                          (and (not allowed-annotations)
                                               (some (lambda (change)
                                                       (acting-annotation-p pdf (aref (pdf-revisions pdf) (1- k)) r
                                                                            (car change)))
                                                     annotations)))))
                          (push (found (if strong :strong :look)
                                       (format nil "~@(~a~), after the signature in object ~d, makes ~
                                                    changes its permissions (/P ~a) do not allow~
                                                    ~:[: it adds or changes annotations, as a viewer ~
                                                    does when someone adds a note~;~]."
                                               (revision-name r) number permission strong)
                                       :rule (concatenate 'string "A certification signature's /P "
                                                                  "allows no changes but validation "
                                                                  "data and document time stamps (1), "
                                                                  "those, form filling and signing "
                                                                  "(2), or those and annotations (3).")
                                       :revision k
                                       :objects (mapcar #'car (append annotations forms))
                                       :method (and strong :signature-bypassed))
                                out)))
                       (kinds
                        ;; after usage rights, which vouch for nothing shown, for the record
                        (push (found (if rights :record :look)
                                     (format nil "~@(~a~), after the signature in object ~d, adds ~
                                                  or changes ~{~a~^, ~}." (revision-name r) number
                                             (remove-duplicates (mapcar (lambda (kind) (change-kind-words pdf r kind))
                                                                        kinds)
                                                                :test #'string=))
                                     :rule (concatenate 'string "Changes after a signature are allowed "
                                                                "when they are signatures, validation "
                                                                "data, form values, annotations or "
                                                                "metadata, and change nothing a page "
                                                                "draws.")
                                     :revision k :objects (mapcar #'car kinds))
                              out))))))
    out))

(defun shadow-findings (pdf covered number rights)
  "The shadow attack on the signature in object NUMBER of PDF, as a list of
one finding or none: objects in COVERED, the save it covers, that the signed
document does not use and a later save brings into use; for the record after
a usage RIGHTS signature."
  (let ((last (last-revision pdf)) (out '()))
    (let ((signed-reach (revision-reach pdf covered)) (final-reach (revision-reach pdf last))
          (shadows '()))
      (maphash (lambda (n v) (declare (ignore v))
                 (unless (gethash n signed-reach)
                   (let ((w (written-in pdf last n)))
                     (when (and w
                                (<= (revision-index w) (revision-index covered))
                                (not (structural-p pdf last n)))
                       (push n shadows)))))
               final-reach)
      (when shadows
        (setf shadows (sort shadows #'<))
        (push (found (if rights :record :strong)
                     (format nil "Object~p ~{~d~^, ~} ~:*~:*~[~;was~:;were~]~* hidden, unused, in the ~
                                  part the ~:[~;usage rights ~]signature in object ~d covers, and ~
                                  brought into use by a later save: ~:[a shadow attack~;as a shadow ~
                                  attack does, though usage rights vouch for nothing shown~]."
                             (length shadows) shadows rights number rights)
                     :rule (concatenate 'string "An object in the signed octets that the signed "
                                                "document never uses, but a later save does, lets "
                                                "what was signed show something else.")
                     :revision (revision-index last) :objects shadows
                     :evidence (loop for n in shadows
                                     repeat 10
                                     append (object-evidence pdf last n))
                     :method (unless rights :signature-bypassed))
              out)))
    out))

(defun first-written-in (pdf revision number)
  "The first save of PDF that wrote the object NUMBER as REVISION has it, its
value the same in every save from there: a later save that writes it out again
word for word changed nothing. NIL when there is none."
  (let ((written (written-in pdf revision number)))
    (loop for before = (and written (plusp (revision-index written))
                            (aref (pdf-revisions pdf) (1- (revision-index written))))
          for old = (and before (revision-object pdf before number))
          while (and old (equal (pdf-indirect-get old :value)
                                (pdf-indirect-get (revision-object pdf revision number) :value)))
          do (setf written (written-in pdf before number)))
    written))

(defun signature-at (pdf revision number)
  "The signature dictionary (one with a /ByteRange) REVISION of PDF holds in the
object NUMBER; NIL when it holds none there."
  (let* ((object (revision-object pdf revision number)) (value (and object (pdf-indirect-get object :value))))
    (and (pdf-dictionary-p value) (consp (pdf-get value "/ByteRange")) value)))

(defun taken-out-in (pdf number signed)
  "The first save of PDF after SIGNED that no longer holds the signature SIGNED
has in the object NUMBER, or whose document no longer leads to it though
SIGNED's does; NIL when every one does, or the last holds the same signature
\(/ByteRange and /Contents) in an object it leads to."
  (let* ((revisions (pdf-revisions pdf)) (last (last-revision pdf)) (dict (signature-at pdf signed number))
         (led-to (gethash number (revision-reach pdf signed))))
    (flet ((same-p (other)
             (and other (every (lambda (key) (equal (pdf-get dict key) (pdf-get other key)))
                               '("/ByteRange" "/Contents"))))
           (led-p (revision number) (or (not led-to) (gethash number (revision-reach pdf revision)))))
      (unless (loop for (other-number other) in (signatures pdf last)
                      thereis (and (same-p other) (led-p last other-number)))
        (loop for k from (1+ (revision-index signed)) below (length revisions)
              for later = (aref revisions k)
              unless (and (same-p (signature-at pdf later number)) (led-p later number))
                return later)))))

(defun taken-out-finding (pdf number signed taker)
  "The finding that the signature in the object NUMBER of the save SIGNED of PDF
was taken out in the save TAKER: worth a look, or for the record for the
usage rights signature of a form's publisher (PERMITTED-RIGHTS-P), which a
reader's program drops on saving the form filled in."
  (let* ((contents (pdf-get (signature-at pdf signed number) "/Contents"))
         (signer (and (stringp contents) (signer-name (string-octets-as-read contents))))
         (rights (permitted-rights-p pdf signed number (third (find number (signatures pdf signed) :key #'first)))))
    (found (if rights :record :look)
           (format nil "The ~:[document was signed~;form's usage rights were signed~] in ~a~@[ by ~a~] (object ~d), ~
                        and the signature was taken out in ~a: ~:[it vouches for nothing the file shows now~;a ~
                        reader's program saving the form filled in drops it so~]."
                   rights (revision-name signed) signer number (revision-name taker) rights)
           :rule (concatenate 'string "A signature is an object of the save it was made in, and stays in the file when "
                                      "a later save frees it, writes over it or drops its field. A signer may clear a "
                                      "signature to change the document and sign it again; so may anyone else, to hide "
                                      "that it was changed after it was signed. Usage rights vouch for nothing the "
                                      "form shows.")
           :revision (revision-index taker) :objects (list number)
           :evidence (object-evidence pdf signed number)
           :steps (list (format nil "Write out ~a and read object ~d there: that is the file as it was signed."
                                (revision-name signed) number)))))

(defun taken-out-findings (pdf)
  "A finding, worth a look, of each signature a save of PDF holds and a later one
takes out (TAKEN-OUT-IN); one whose /ByteRange is of only zeros was never made.
Takes time in proportion to the entries of all the saves."
  (let ((revisions (pdf-revisions pdf)) (told '()) (out '()))
    (loop for k from 0 below (1- (length revisions))
          for signed = (aref revisions k)
          do (loop for number in (sort (loop for n being the hash-keys of (revision-entries signed)
                                             when (and (plusp n) (signature-at pdf signed n)) collect n)
                                       #'<)
                   for range = (pdf-array-items (pdf-get (signature-at pdf signed number) "/ByteRange"))
                   for taker = (and (notevery #'eql range '(0 0 0 0)) (taken-out-in pdf number signed))
                   when (and taker (not (member (cons number taker) told :test #'equal)))
                     do (push (cons number taker) told)
                        (push (taken-out-finding pdf number signed taker) out)))
    (nreverse out)))

(defun check-signatures (pdf)
  "Each signature: what it claims, whether its bytes cover its whole save,
what later saves change, and objects hidden in the signed part brought into
use later; and the signatures a later save takes out."
  (let* ((last (last-revision pdf)) (octets (pdf-octets pdf)) (out '()))
    (dolist (signature (signatures pdf last))
      (guarding-item (out "the signature in object ~d" (first signature))
        (destructuring-bind (number dict field) signature
          (let* ((items (pdf-array-items (dref pdf last dict "/ByteRange")))
                 (range (if (= (length items) 4) (mapcar (lambda (item) (deref pdf last item)) items) items))
                 (written (first-written-in pdf last number))
                 (read-end (and (= (length range) 4) (every #'integerp range) (+ (third range) (fourth range))))
                 (base (and read-end (signed-base pdf range)))
                 (signed-end (and read-end (+ read-end base)))
                 (covered (and signed-end (signed-revision pdf signed-end)))
                 (gap-ok (and signed-end (signed-gap-p octets range base)))
                 ;; how the range does not fit the file as it would after a change in place, NIL when it does
                 (misfit (and signed-end
                              (cond ((not gap-ok) "the octets it leaves out are not its own /Contents here")
                                    ((not (or covered (folded-save-end-p pdf signed-end)))
                                     "it ends where no save of the file ends"))))
                 ;; the save it was signed in still a save of its own: written in a later save, or one ending
                 ;; where its range ends
                 (stands (or covered (and signed-end (folded-save-end-p pdf signed-end))
                             (and written (plusp (revision-index written)))))
                 ;; written again whole: the range does not fit, and the file shows a program wrote it anew
                 (signs (and misfit (multiple-value-call #'cons (rewrite-signs pdf number range base stands written))))
                 (rewritten (and (car signs) t))
                 (sign-words (append (car signs) (cdr signs)))
                 (status nil)
                 (contents (dref pdf last dict "/Contents"))
                 (raw (and (stringp contents) (string-octets-as-read contents)))
                 (reference (find-if (lambda (r) (name-p (pdf-get (deref pdf last r) "/TransformMethod") "/DocMDP"))
                                     (pdf-array-items (dref pdf last dict "/Reference"))))
                 (rights (and (not reference)
                              (find-if (lambda (r) (let ((method (pdf-get (deref pdf last r) "/TransformMethod")))
                                                     (or (name-p method "/UR3") (name-p method "/UR"))))
                                       (pdf-array-items (dref pdf last dict "/Reference")))
                              t))
                 (permitted (and rights (permitted-rights-p pdf last number field)))
                 (permission (or (let ((p (pdf-get (dref pdf last (deref pdf last reference) "/TransformParams") "/P")))
                                   (and (integerp p) p))
                                 (and reference 2)))
                 (evidence (append (object-evidence pdf last number)
                                   (key-evidence pdf last number "/ByteRange")))
                 (steps (list (if read-end
                                  (format nil "Read /ByteRange [~{~a~^ ~}] in object ~d: the octets from ~a for ~a, ~
                                               and from ~a for ~a, are what was signed."
                                          range number (first range) (second range) (third range) (fourth range))
                                  (format nil "Read /ByteRange in object ~d: ~:d item~:p, not four integers."
                                          number (length items))))))
            (push (found :record (format nil "~a signature~@[ in field ~s~] (object ~d)~@[ by ~a~]~@[, dated ~a~]~
                                              ~@[, for ~s~]~@[, ~a~]; its certificate is not judged here."
                                         (cond (reference "A certification") (rights "A usage rights")
                                               (t "An approval"))
                                         field number (and raw (signer-name raw))
                                         (let ((m (dref pdf last dict "/M"))) (and (stringp m) (pdf-date-words m)))
                                         (let ((reason (dref pdf last dict "/Reason")))
                                           (and (stringp reason) reason))
                                         (name-text (dref pdf last dict "/SubFilter")))
                         :rule (concatenate 'string "A signature dictionary says who signed, when, why and how, and "
                                                    "/ByteRange names the octets it vouches for.")
                         :revision (if written (revision-index written) (revision-index last)) :objects (list number)
                         :evidence evidence :steps steps)
                  out)
            (guarding-item (out "the digest of the signature in object ~d" number)
              (let ((signed (and signed-end (notevery #'zerop range) (signed-ranges octets range base))))
                (when signed
                  (multiple-value-bind (finding met)
                      (digest-finding number (revision-index last) octets signed raw (dref pdf last dict "/SubFilter")
                                      range permitted evidence steps :misfit misfit :rewritten rewritten
                                      :signs sign-words)
                    (setf status met)
                    (push finding out)))))
            (cond ((not signed-end)
                   (push (found :look (format nil "The signature in object ~d has a /ByteRange that cannot be read ~
                                                   here (~:d item~:p, not four integers): none of the signature's ~
                                                   checks is made, so it vouches for nothing that can be trusted ~
                                                   here." number (length items))
                                :rule (concatenate 'string "A /ByteRange is pairs of an offset and a length. Signing "
                                                           "programs write two pairs, four integers, leaving out the "
                                                           "signature's /Contents; only such a range is read here. "
                                                           "Another range, three pairs say, is set beside neither "
                                                           "the file's saves nor the digest the signature holds, so "
                                                           "a range written so passes every check unmade. A writer "
                                                           "that gives more pairs is no forgery by that alone.")
                                :revision (revision-index last)
                                :objects (list number)
                                :evidence evidence
                                :steps steps)
                         out))
                  ((every #'zerop range)
                   (push (found :look (format nil "The signature in object ~d has a /ByteRange of only zeros, the ~
                                                   value written before signing: it was never completed and vouches ~
                                                   for nothing." number)
                                :rule (concatenate 'string "A signing program writes /ByteRange [0 0 0 0] as a "
                                                           "placeholder and sets the octets it signs once it signs.")
                                :revision (revision-index last)
                                :objects (list number)
                                :evidence evidence
                                :steps steps)
                         out))
                  ((and permitted (not (signed-gap-p octets range base)) (null covered))
                   (push (found :record (format nil "The usage rights signature in object ~d was made over another ~
                                                     layout of the file: its /ByteRange leaves out no /Contents here ~
                                                     and ends where no save ends. A program wrote the file again ~
                                                     after its publisher signed it, as one that saves a filled form ~
                                                     or joins files does; usage rights vouch for nothing shown."
                                                number)
                                :rule (concatenate 'string "A program that writes a file anew moves every object and "
                                                           "keeps a signature's /ByteRange as it was: the range then "
                                                           "fits nothing in the file. A range that leaves out its own "
                                                           "/Contents and stops short, or ends at a save and leaves "
                                                           "out "
                                                           "more, was made over this layout.")
                                :revision (revision-index last)
                                :objects (list number)
                                :evidence evidence
                                :steps steps)
                         out))
                  ((and (> signed-end (length octets)) (contents-moved-p pdf last number range base) rewritten)
                   (push (found :look (format nil "The signature in object ~d was made over another layout of the ~
                                                   file. ~a The octets signed are not these, and what was signed ~
                                                   cannot be compared here; ask for the file as it was signed."
                                              number
                                              (rewritten-words (format nil "it covers ~:d octets, the file has ~:d, ~
                                                                            and it leaves out octets ~a to ~a, where ~
                                                                            this file has other octets than its ~
                                                                            /Contents"
                                                                       signed-end (length octets)
                                                                       (+ base (second range)) (+ base (third range)))
                                                               sign-words))
                                :rule *rewritten-rule*
                                :revision (revision-index last)
                                :objects (list number)
                                :evidence evidence
                                :steps steps)
                         out))
                  ((and (> signed-end (length octets)) (contents-moved-p pdf last number range base))
                   ;; strong only with a second measure: an amount grown where too few line feeds lie for it, never
                   ;; where cross-reference entries show line ends changed
                   (let ((strong (and written
                                      (not (entry-line-ends-changed pdf))
                                      (nth-value 1 (line-ends-changed
                                                    pdf (list (cons (revision-end written) signed-end)))))))
                     (push (found (if strong :strong :look)
                                  (format nil "The signature in object ~d was made over another layout of the ~
                                               file: its /ByteRange leaves out octets ~a to ~a and covers ~:d, ~
                                               where this file has ~:d octets and other octets in that gap, and ~
                                               nothing shows the file was written again: the octets signed are ~
                                               not these.~:[ What else changed cannot be told here.~;~]"
                                          number (+ base (second range)) (+ base (third range)) signed-end
                                          (length octets) strong)
                                  :rule (concatenate 'string "A signature's /ByteRange leaves out its own /Contents "
                                                             "in the file it was made over.")
                                  :revision (revision-index last)
                                  :objects (list number)
                                  :evidence evidence
                                  :steps steps
                                  :method (and strong :signed-octets-changed))
                           out)))
                  ((> signed-end (length octets))
                   (push (found :look (format nil "The signature in object ~d covers ~:d octets, and the file has ~
                                                   ~:d: the file was cut short after it was signed."
                                              number signed-end (length octets))
                                :rule "A signature's /ByteRange ends within the file it is in."
                                :revision (revision-index last)
                                :objects (list number)
                                :evidence evidence
                                :steps steps)
                         out))
                  (t
                   ;; written again whole and the digest not told: said once, in place of the range's findings
                   (when (and rewritten (null status))
                     (push (found :look (format nil "The signature in object ~d does not vouch for this file as it ~
                                                     lies. ~a Whether its octets are those it signed is not ~
                                                     checked." number (rewritten-words misfit sign-words))
                                  :rule *rewritten-rule*
                                  :revision (revision-index last)
                                  :objects (list number)
                                  :evidence evidence
                                  :steps steps)
                           out))
                   (unless (or gap-ok rewritten)
                     (push (found :strong (format nil "The signature in object ~d leaves out more than its own ~
                                                       value: its /ByteRange does not begin at 0 or its gap is not ~
                                                       just /Contents." number)
                                  :rule (concatenate 'string "A signature's /ByteRange covers the file from octet 0, "
                                                             "leaving out only the <...> of its own /Contents.")
                                  :revision (revision-index last) :objects (list number)
                                  :evidence (append evidence (and (< -1 (+ base (second range)) (length octets))
                                                                  (octets-evidence "Where the gap begins"
                                                                                   octets
                                                                                   (+ base (second range))
                                                                                   (min (length octets)
                                                                                        (+ base (second range) 16)))))
                                  :method :signature-bypassed)
                           out))
                   (cond ((and (null covered) (folded-save-end-p pdf signed-end))
                          (push (found :record (format nil "The signature in object ~d covers a save among those ~
                                                            read as one (*palimpsest-most-revisions*): what the ~
                                                            saves after it change was not compared." number)
                                       :rule (concatenate 'string "Past the most saves taken apart, the last ones "
                                                                  "are read as one, so a later change cannot be "
                                                                  "told apart from what was signed.")
                                       :revision (revision-index last)
                                       :objects (list number)
                                       :evidence evidence
                                       :steps steps)
                                out))
                         ((null covered)
                          (unless rewritten
                            (push (found :strong (if (revision-of-offset pdf signed-end)
                                                     (format nil "The signature in object ~d stops short: its bytes ~
                                                                  end at ~a, before the save they fall in ends."
                                                             number (offset-words signed-end))
                                                     (format nil "The signature in object ~d runs past the end of its ~
                                                                  save: its bytes end at ~a, over data after the last ~
                                                                  save." number (offset-words signed-end)))
                                         :rule (concatenate 'string "A signature covers the whole of the save it was "
                                                                    "made in, to the end of its %%EOF line.")
                                         :revision (revision-index last)
                                         :objects (list number)
                                         :evidence evidence
                                         :steps steps
                                         :method :signature-bypassed)
                                  out)))
                         ((and written (not rewritten) (/= (revision-index covered) (revision-index written)))
                          (push (found :strong (format nil "The signature in object ~d, written in ~a, covers only up ~
                                                            to the end of ~a."
                                                       number (revision-name written) (revision-name covered))
                                       :rule "A signature covers the save it is written in."
                                       :revision (revision-index written)
                                       :objects (list number)
                                       :evidence evidence
                                       :steps steps
                                       :method :signature-bypassed)
                                out)))
                   ;; what later saves change
                   (when covered
                     (setf out (append (later-save-findings pdf covered number rights permission) out))
                     ;; shadow attacks: in the signed part, unused, then used
                     (setf out (append (shadow-findings pdf covered number rights) out)))))))))
    (append (taken-out-findings pdf) out)))
