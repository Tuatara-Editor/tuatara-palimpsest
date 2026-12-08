;;;; signatures.lisp --- A PDF's signatures and what was changed after them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:palimpsest)

;;; Signatures

(defun signer-name (octets)
  "Who signed, as a signature's PKCS#7 data OCTETS (SignedData) says, read
as data: the common name (CN) of the subject of the certificate its first
signer names, by issuer and serial number or by its key's identifier, or
the whole subject when it gives no CN (DER-NAME-PARTS); NIL when no
certificate it holds is the signer's."
  (multiple-value-bind (tag from to) (der-item octets 0 (length octets))
    (when (eql tag #x30)
      (destructuring-bind (&optional type content &rest more) (der-items octets from to)
        (declare (ignore type more))
        (when (eql (first content) #xA0)
          (multiple-value-bind (tag from to) (der-item octets (second content) (third content))
            (when (eql tag #x30)
              (let* ((items (der-items octets from to))
                     (certificates (find #xA0 items :key #'first))
                     (signers (car (last items)))
                     (signer (and (eql (first signers) #x31)
                                  (first (der-items octets (second signers) (third signers)))))
                     (id (and (eql (first signer) #x30) (second (der-items octets (second signer) (third signer))))))
                (flet ((same-p (a b)
                         (and a b (= (- (third a) (second a)) (- (third b) (second b)))
                              (not (mismatch octets octets :start1 (second a) :end1 (third a)
                                                           :start2 (second b) :end2 (third b))))))
                  (when (and certificates id)
                    (loop with at = (second certificates) and end = (third certificates)
                          while (< at end)
                          do (multiple-value-bind (tag cfrom cto next) (der-item octets at end)
                               (declare (ignore cfrom cto))
                               (unless tag (return nil))
                               (multiple-value-bind (serial issuer subject) (certificate-fields octets at next)
                                 (when (and subject
                                            (case (first id)
                                              ;; issuer and serial number
                                              (#x30 (destructuring-bind (&optional name number &rest more)
                                                        (der-items octets (second id) (third id))
                                                      (declare (ignore more))
                                                      (and (same-p name issuer) (same-p number serial))))
                                              ;; the key's identifier, written in the certificate's extensions
                                              (#x80 (and (< (second id) (third id))
                                                         (search octets octets :start1 (second id) :end1 (third id)
                                                                               :start2 (third subject) :end2 next)))))
                                   (return (let ((parts (der-name-parts octets (second subject) (third subject))))
                                             (or (cdr (assoc "CN" parts :test #'string=))
                                                 (der-name octets (second subject) (third subject)))))))
                               (setf at next)))))))))))))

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

(defun save-reach (pdf revision)
  "What decides the kind of a change REVISION makes, as two hash tables of
object numbers: those some page draws with (DRAWN-NUMBERS) and those the
catalogue's /DSS leads to, the signatures' validation data; and the numbers
of its document information and XMP metadata as a third value. Kept for the
revision."
  (values-list
   (kept-for-pdf (pdf :save-reach revision)
     (let ((root (catalogue pdf revision)))
       (list (drawn-numbers pdf revision)
             (if (pdf-get root "/DSS")
                 (reachable pdf revision :from (list (pdf-get root "/DSS")))
                 (make-hash-table))
             (remove nil (list (pdf-ref-p (pdf-get (revision-trailer revision) "/Info"))
                               (pdf-ref-p (pdf-get root "/Metadata")))))))))

(defun change-kind (pdf before after number)
  "What a change to the object NUMBER from BEFORE to AFTER is: :annotation,
:form, :signature, :time-stamp (a document time stamp), :security (the
signatures' validation data, the catalogue's /DSS and what it leads to),
:metadata (the document information or the XMP metadata), :unseen (drawn by
no page: an appearance's font or picture, say), or :content (anything a page
draws with, a page, the page tree or the catalogue changed otherwise, which
changes what the document shows or does)."
  (let* ((new (deref pdf after (list :ref number 0))) (old (deref pdf before (list :ref number 0)))
         (subtype (pdf-get new "/Subtype"))
         (type (if (eql number (pdf-ref-p (pdf-get (revision-trailer after) "/Root")))
                   "/Catalog"
                   (pdf-get new "/Type"))))
    (flet ((without (dict keys) (remove-if (lambda (p) (member (car p) keys :test #'string=)) dict)))
      (multiple-value-bind (drawn security metadata) (save-reach pdf after)
        (cond ((name-p type "/DocTimeStamp") :time-stamp)
              ((or (name-p type "/Sig") (pdf-get new "/ByteRange")) :signature)
              ((or (name-p type "/DSS")
                   (pdf-get new "/VRI")
                   (pdf-get new "/Certs")
                   (pdf-get new "/OCSPs")
                   (pdf-get new "/CRLs")
                   (and (gethash number security) (not (gethash number drawn))))
               :security)
              ((or (name-p type "/Annot") (and (stringp subtype) (pdf-get new "/Rect") (not (pdf-get new "/FT"))))
               :annotation)
              ((or (pdf-get new "/FT") (pdf-get new "/Fields") (and (pdf-get new "/T") (pdf-get new "/Kids"))) :form)
              ((and (pdf-dictionary-p old) (pdf-dictionary-p new) (name-p type "/Page")
                    (equal (without old '("/Annots")) (without new '("/Annots"))))
               :annotation)
              ((and (pdf-dictionary-p old) (pdf-dictionary-p new) (name-p type "/Catalog")
                    (equal (without old '("/AcroForm" "/DSS" "/Extensions" "/Perms" "/Metadata"))
                           (without new '("/AcroForm" "/DSS" "/Extensions" "/Perms" "/Metadata"))))
               (cond ((equal (without old '("/DSS" "/Extensions")) (without new '("/DSS" "/Extensions"))) :security)
                     ((equal (without old '("/DSS" "/Extensions" "/Metadata"))
                             (without new '("/DSS" "/Extensions" "/Metadata")))
                      :metadata)
                     (t :form)))
              ((or (gethash number drawn) (name-p type "/Catalog") (name-p type "/Pages")) :content)
              ((member number metadata) :metadata)
              ((let ((roles (roles-of pdf after))) (search "annotation" (or (gethash number roles) ""))) :annotation)
              (t :unseen))))))

(defun save-change-kinds (pdf revision)
  "What each object REVISION, a later save of PDF, adds or changes is to the
document, as a list of (NUMBER . KIND) (CHANGE-KIND), worked out once for
the save."
  (kept-for-pdf (pdf :change-kinds revision)
    (let ((before (aref (pdf-revisions pdf) (1- (revision-index revision)))))
      (loop for n in (append (revision-changed revision) (revision-added revision))
            collect (cons n (change-kind pdf before revision n))))))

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
  "True when RANGE, a signature's /ByteRange of four numbers counted from
BASE in OCTETS, begins at BASE and leaves out only a <...> string, its own
/Contents."
  (destructuring-bind (from gap after length) range
    (declare (ignore length))
    (and (zerop from)
         (<= 0 gap)
         (< gap after)
         (< (+ base after) (length octets))
         (= (aref octets (+ base gap)) 60)
         (= (aref octets (+ base after -1)) 62))))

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

(defun check-signatures (pdf)
  "Each signature: what it claims, whether its bytes cover its whole save,
what later saves change, and objects hidden in the signed part brought into
use later."
  (let* ((last (last-revision pdf)) (octets (pdf-octets pdf)) (out '()))
    (dolist (signature (signatures pdf last))
      (guarding-item (out "the signature in object ~d" (first signature))
        (destructuring-bind (number dict field) signature
          (let* ((range (pdf-array-items (dref pdf last dict "/ByteRange")))
                 (written (written-in pdf last number))
                 (read-end (and (= (length range) 4) (every #'integerp range) (+ (third range) (fourth range))))
                 (base (and read-end (signed-base pdf range)))
                 (signed-end (and read-end (+ read-end base)))
                 (covered (and signed-end (signed-revision pdf signed-end)))
                 (contents (dref pdf last dict "/Contents"))
                 (raw (and (stringp contents) (string-octets-as-read contents)))
                 (reference (find-if (lambda (r) (name-p (pdf-get (deref pdf last r) "/TransformMethod") "/DocMDP"))
                                     (pdf-array-items (dref pdf last dict "/Reference"))))
                 (rights (and (not reference)
                              (find-if (lambda (r) (let ((method (pdf-get (deref pdf last r) "/TransformMethod")))
                                                     (or (name-p method "/UR3") (name-p method "/UR"))))
                                       (pdf-array-items (dref pdf last dict "/Reference")))
                              t))
                 (permission (or (let ((p (pdf-get (dref pdf last (deref pdf last reference) "/TransformParams") "/P")))
                                   (and (integerp p) p))
                                 (and reference 2)))
                 (evidence (append (object-evidence pdf last number)
                                   (key-evidence pdf last number "/ByteRange")))
                 (steps (list (format nil "Read /ByteRange [~{~a~^ ~}] in object ~d: the octets from ~a for ~a, and ~
                                           from ~a for ~a, are what was signed."
                                      range number (first range) (second range) (third range) (fourth range)))))
            (push (found :record (format nil "~a signature~@[ in field ~s~] (object ~d)~@[ by ~a~]~@[, dated ~a~]~
                                              ~@[, for ~s~]~@[, ~a~]; it is not checked here, only what it covers."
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
            (cond ((not signed-end)
                   (push (found :strong (format nil "The signature in object ~d has a /ByteRange that cannot be read: ~
                                                     it vouches for nothing that can be told." number)
                                :rule "A /ByteRange is four numbers."
                                :revision (revision-index last)
                                :objects (list number)
                                :evidence evidence
                                :method :signature-bypassed)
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
                  ((and rights (permitted-rights-p pdf last number field)
                        (not (signed-gap-p octets range base)) (null covered))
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
                   (let ((gap-ok (signed-gap-p octets range base)))
                     (unless gap-ok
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
                             out)))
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
                          (push (found :strong (if (revision-of-offset pdf signed-end)
                                                   (format nil "The signature in object ~d stops short: its bytes end ~
                                                                at ~a, before the save they fall in ends."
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
                                out))
                         ((and written (/= (revision-index covered) (revision-index written)))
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
                     (loop for k from (1+ (revision-index covered)) below (length (pdf-revisions pdf))
                           do (let* ((r (aref (pdf-revisions pdf) k))
                                     (kinds (save-change-kinds pdf r))
                                     (content (remove :content kinds :key #'cdr :test-not #'eq))
                                     (annotations (remove :annotation kinds :key #'cdr :test-not #'eq))
                                     (forms (remove-if-not (lambda (kind) (member kind '(:form :signature)))
                                                           kinds :key #'cdr))
                                     (allowed-annotations (or (null permission) (>= permission 3)))
                                     (allowed-forms (or (null permission) (>= permission 2))))
                                (cond (content
                                       (push (found (if rights :record :strong)
                                                    (format nil "~@(~a~), after the ~:[~;usage rights ~]signature in ~
                                                                 object ~d, changes what the document shows (object~p ~
                                                                 ~{~d~^, ~}): ~:[the signature does not vouch for what ~
                                                                 is shown~;usage rights let a reader's program save a ~
                                                                 form filled in, and vouch for nothing it shows~]."
                                                            (revision-name r)
                                                            rights
                                                            number
                                                            (length content)
                                                            (mapcar #'car content)
                                                            rights)
                                                    :rule (concatenate 'string "Saves after a signature may add "
                                                                               "signatures, validation data, form "
                                                                               "values and annotations as its "
                                                                               "permissions allow; any other change "
                                                                               "alters what was signed.")
                                                    :revision k :objects (mapcar #'car content)
                                                    :details (loop for (n) in content
                                                                   repeat 20
                                                                   collect (format nil "object ~d~@[, ~a~]"
                                                                                   n
                                                                                   (role-words pdf r n)))
                                                    :evidence (loop for (n) in content
                                                                    repeat 10
                                                                    append (object-evidence pdf r n))
                                                    :method (unless rights :signature-bypassed))
                                             out))
                                      ((or (and annotations (not allowed-annotations))
                                           (and forms (not allowed-forms)))
                                       (push (found :strong (format nil "~@(~a~), after the signature in object ~d, ~
                                                                         makes changes its permissions (/P ~a) do not ~
                                                                         allow." (revision-name r) number permission)
                                                    :rule (concatenate 'string "A certification signature's /P allows "
                                                                               "no changes but validation data and "
                                                                               "document time stamps (1), those, form "
                                                                               "filling and signing (2), or those and "
                                                                               "annotations (3).")
                                                    :revision k
                                                    :objects (mapcar #'car (append annotations forms))
                                                    :method :signature-bypassed)
                                             out))
                                      (kinds
                                       ;; after usage rights, which vouch for nothing shown, for the record
                                       (push (found (if rights :record :look)
                                                    (format nil "~@(~a~), after the signature in object ~d, adds ~
                                                                 or changes ~{~a~^, ~}." (revision-name r) number
                                                            (remove-duplicates
                                                              (mapcar (lambda (k)
                                                                        (ecase (cdr k)
                                                                          (:annotation "annotations")
                                                                          (:form "form values")
                                                                          (:signature "signatures")
                                                                          (:time-stamp "document time stamps")
                                                                          (:security "validation data")
                                                                          (:metadata "metadata")
                                                                          (:unseen
                                                                           "objects no page draws")))
                                                                      kinds)
                                                              :test #'string=))
                                                    :rule (concatenate 'string "Changes after a signature are allowed "
                                                                               "when they are signatures, validation "
                                                                               "data, form values, annotations or "
                                                                               "metadata, and change nothing a page "
                                                                               "draws.")
                                                    :revision k :objects (mapcar #'car kinds))
                                             out)))))
                     ;; shadow attacks: in the signed part, unused, then used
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
                               out))))))))))
    out))
