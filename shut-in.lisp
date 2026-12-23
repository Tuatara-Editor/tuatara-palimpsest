;;;; shut-in.lisp --- Each file read in a Tuatara of its own, shut in, what it found sent back as data.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; palimpsest reads files made to deceive, and some are made to do harm. So
;;;; every piece of work that reads one (examining it, showing one of its
;;;; objects, drawing a copy of it, reading it to set beside others) runs in a
;;;; Tuatara of its own shut in by the sandbox (SANDBOX-CALL): one file to a
;;;; process, read only, with its own memory and time, and one directory it
;;;; writes in. What comes back is data: words, numbers and lists, and the
;;;; files it wrote, read back within limits. The editor builds its buffers
;;;; from that alone. Work that runs out of memory or time ends there and is
;;;; said; the editor goes on.

(in-package #:palimpsest)

(define-package-setting *palimpsest-seconds* 3600
  "The most seconds the work on one file may take: examining it, showing one
of its objects, drawing a copy of it, or reading it to set beside others.
Past it the work is stopped and the report says so.
- a time, 1 second or more: seconds, or words such as \"90s\" or \"2h\"; an
  hour by default."
  :values (seconds 1 *))

(defvar *palimpsest-shut-in* t
  "True to read each file in a Tuatara of its own, shut in (SHUT-IN), as
palimpsest always does; NIL to read it in the editor itself, which only the
package's tests do.")

(defparameter *carried-settings*
  '("largest-file" "largest-stream" "most-decoded" "most-objects" "most-revisions" "largest-written"
    "largest-shown" "scan-pixels" "strong-colour" "look-colour" "not-judged-colour" "strong-line" "look-line"
    "not-judged-line" "draw-seconds" "slow-page-seconds")
  "The settings the work on a file is done by, carried to the Tuatara it runs
in, which reads no init file: each the name of *PALIMPSEST-NAME*, defined in
the files loaded after this one.")

(defun carried-symbols ()
  "The symbols of *CARRIED-SETTINGS*."
  (mapcar (lambda (name) (find-symbol (string-upcase (format nil "*palimpsest-~a*" name)) :tuatara-user))
          *carried-settings*))

(defvar *shut-in-progress* (lambda (value) (sandbox-call-report value))
  "What work run by SHUT-IN tells how far it has got, a function of one value
of words, numbers and lists of them.")

(defvar *skips-directory* nil
  "The directory the editor makes the file in that asks for a page slow to
draw to be skipped (SKIP-FILE), as the work on a file is given it; NIL where
no page can be skipped.")

(defun skip-file (directory page)
  "The native name of the empty file in DIRECTORY that asks for the drawing of
page PAGE, counting from 1, to be skipped once it is slow."
  (path-join directory (format nil "skip-page-~d" page)))

(define-condition check-stopped (error)
  ((words :initarg :words :reader check-stopped-words))
  (:report (lambda (condition stream) (write-string (check-stopped-words condition) stream)))
  (:documentation "The work on a file ran out of memory or time and was stopped; WORDS say so."))

(defun shut-in-memory ()
  "The memory the Tuatara reading one file may take: 1 gibibyte (GiB) and
three times *PALIMPSEST-LARGEST-FILE*, which it holds whole."
  (+ (expt 2 30) (* 3 *palimpsest-largest-file*)))

(defun plain-data (value)
  "VALUE, what work on a file returned, with JSON's arrays as lists and its
null as NIL, so that it reads the same whether it came back as JSON or not."
  (cond ((eq value :null) nil)
        ((stringp value) value)
        ((vectorp value) (map 'list #'plain-data value))
        ((consp value) (mapcar #'plain-data value))
        (t value)))

(defun call-with-settings (settings function)
  "Call FUNCTION with each of *CARRIED-SETTINGS* bound to its value in
SETTINGS, the list SHUT-IN carries, in the same order."
  (progv (carried-symbols) settings (funcall function)))

(defun shut-in-file-limit ()
  "The largest file the work shut in may write: a revision of the largest
file examined, or a copy of it with a save more (twice
*PALIMPSEST-LARGEST-FILE*), or the pieces of a report (*PIECES-OCTETS-MOST*),
whichever is larger, and 1 MiB."
  (+ (max (* 2 *palimpsest-largest-file*) *pieces-octets-most*) (* 1024 1024)))

(defun shut-in (function paths directory label &key arguments progress)
  "Run FUNCTION, a symbol naming work on a file, on PATHS (one file, or for work
that reads none, none) and DIRECTORY, which it writes in, as (FUNCTION PATHS
DIRECTORY :SETTINGS S . ARGUMENTS), S the values of *CARRIED-SETTINGS*. It runs
in a Tuatara of its own shut in (SANDBOX-CALL), with SHUT-IN-MEMORY and
*PALIMPSEST-SECONDS*; or, while *PALIMPSEST-SHUT-IN* is NIL, here. PROGRESS, a
function of one value, is given what it tells of how far it has got. It may
write files as large as SHUT-IN-FILE-LIMIT. Returns what it returned
\(PLAIN-DATA). A CHECK-STOPPED, LABEL beginning its words, when it ran out of
memory or time; the job stopped when it was asked to; any other failure an error
saying why."
  (let ((arguments (list* :settings (mapcar #'symbol-value (carried-symbols)) arguments)))
    (if (not *palimpsest-shut-in*)
        (let ((*shut-in-progress* (lambda (value) (when progress (funcall progress (plain-data value))))))
          (plain-data (apply function paths directory arguments)))
        (multiple-value-bind (result failure outcome)
            (sandbox-call function paths directory
                          :arguments arguments :seconds *palimpsest-seconds* :memory (shut-in-memory) :label label
                          :file-limit (shut-in-file-limit)
                          :progress (and progress (lambda (value) (funcall progress (plain-data value)))))
          (case outcome
            (:done (plain-data result))
            (:memory (error 'check-stopped
                            :words (format nil "~a stopped: it needed more than ~a of memory" label
                                           (octets-words (shut-in-memory) :binary t))))
            (:timeout (error 'check-stopped
                             :words (format nil "~a stopped: it took more than ~:d seconds" label
                                            *palimpsest-seconds*)))
            (:cancelled (job-check-stop) (error "~a" failure))
            (t (error "~a" failure)))))))

(defun shut-in-octets (directory name limit)
  "The octets of the file NAME that work run by SHUT-IN wrote in DIRECTORY, at
most LIMIT of them; NIL when it wrote none. An error when it is larger."
  (let ((path (path-join directory name)))
    (and (eq :regular (path-kind path :follow nil))
         (file-octets path :limit limit :follow nil))))

(defun work-directory ()
  "A new directory for work on a file to write in, for you alone, deleted by
the caller once read (DELETE-TREE)."
  (new-private-directory (private-cache-directory "palimpsest-work/") :hold nil))

(defmacro with-work-directory ((directory) &body body)
  "Run BODY with DIRECTORY a new directory for work on a file (WORK-DIRECTORY),
deleted with all in it after, however BODY ends."
  `(let ((,directory (work-directory)))
     (unwind-protect (progn ,@body)
       (ignore-errors (delete-tree ,directory)))))

;;; Pieces of a list sent back as data

(defun shown-text (pieces)
  "PIECES, as COLLECTING-PIECES makes them, made into what SET-MADE-TEXT
shows, as a list: the text as UTF-8 octets, the parts of it in a face and its
buttons (PIECES-TEXT). Made on the thread that calls it, a job's, so that the
editor shows it without encoding it again; and held in a quarter of the
memory its characters would take. O(size of the text)."
  (multiple-value-bind (text spans buttons) (pieces-text pieces)
    (list (string-octets text) spans buttons)))

(defparameter *piece-faces* '(:link :heading :list-label :list-dim :list-note :warning :strong :diff.plus :diff.minus)
  "The faces the pieces of a report or a list made from a file are shown in;
a face named by work on a file that is not one of them is let go.")

(defparameter *pieces-octets-most* (* 64 1024 1024)
  "The most octets of the text of a report or a list made from a file that
are read back from the work on it (DATA-PIECES), 64 mebibytes (MiB).")

(defun pieces-data (pieces directory)
  "PIECES, as COLLECTING-PIECES makes them, their actions lists of a keyword
and words or numbers (as REPORT-PIECES makes them), as data: their texts
written together into the file pieces.txt in DIRECTORY, as UTF-8, and a list
of (OCTETS FACE ACTION) for each, OCTETS the length of its text written, FACE
and the keyword of ACTION in lower case. The text written stops short of
*PIECES-OCTETS-MOST* octets, as DATA-PIECES reads no more; the pieces that do
not fit are left out and a last piece says so."
  (flet ((word (thing) (if (symbolp thing) (string-downcase (symbol-name thing)) thing)))
    (let ((encoded '()) (data '()) (total 0))
      (dolist (piece pieces)
        (multiple-value-bind (text face action)
            (cond ((stringp piece) (values piece nil nil))
                  ((and (consp (cdr piece)) (consp (cddr piece))) (values (first piece) (second piece) (third piece)))
                  (t (values (car piece) (cdr piece) nil)))
          (let ((octets (string-octets text)))
            (when (> (+ total (length octets)) (- *pieces-octets-most* 200))
              (let ((note (string-octets (format nil "~%The rest is left out: it is more than ~a."
                                                 (octets-words *pieces-octets-most* :binary t)))))
                (push note encoded)
                (push (list (length note) "warning" nil) data))
              (return))
            (incf total (length octets))
            (push octets encoded)
            (push (list (length octets) (and face (word face)) (and (consp action) (mapcar #'word action))) data))))
      (let ((all (make-array (reduce #'+ encoded :key #'length) :element-type '(unsigned-byte 8))) (at 0))
        (dolist (octets (nreverse encoded))
          (replace all octets :start1 at)
          (incf at (length octets)))
        (write-new-file (path-join directory "pieces.txt") all))
      (nreverse data))))

(defun data-pieces (data directory action-function)
  "The pieces DATA and the file pieces.txt in DIRECTORY stand for (PIECES-DATA),
as COLLECTING-PIECES makes them: each face one of *PIECE-FACES*, else none; each
action what ACTION-FUNCTION, called with the action's words and numbers, its
first the word naming it, makes of it, a function or NIL. What does not fit is
let go; past the text written, nothing more. An error when the text is larger
than *PIECES-OCTETS-MOST*."
  (let ((octets (or (shut-in-octets directory "pieces.txt" *pieces-octets-most*) #())) (at 0) (pieces '()))
    (loop for entry in data
          for (count face action) = (and (listp entry) entry)
          while (and (integerp count) (<= 0 count (- (length octets) at)))
          do (let* ((text (octets-string octets :start at :end (+ at count)))
                    (face (and (stringp face) (find face *piece-faces* :key #'symbol-name :test #'string-equal)))
                    (made (and (consp action) (stringp (first action))
                               (funcall action-function action))))
               (incf at count)
               (push (cond (made (list text face made)) (face (cons text face)) (t text)) pieces)))
    (nreverse pieces)))
