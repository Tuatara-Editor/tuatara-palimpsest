;;;; test/bench.lisp --- palimpsest's speed benchmarks: examining files and their reports, run by Tuatara's harness.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run with the package loaded and Tuatara's test system, by the speed
;;;; harness (speed-env.sh TREE REPOSITORY), which gives the SPEED-...
;;;; functions used here. One session, 120 x 50, on invented files only: a
;;;; PDF of many saves written here, whose report is long; the package's own
;;;; test PDFs and a JPEG of its test data. Each file is examined as M-x
;;;; palimpsest examines it, shut in, with keys typed meanwhile; the report
;;;; is shown, moved through and paged; the directory of test PDFs is
;;;; compared (M-x palimpsest-compare-files), keys typed meanwhile; then the
;;;; processor at rest. Each figure is printed on a SPEED line beside its
;;;; budget, with OVER when it is past it.

(in-package #:tuatara.tests)

(defparameter *palimpsest-bench-saves* 200
  "How many saves after the first the invented PDF of a long report has.")

(defparameter *palimpsest-bench-pages* 8
  "How many pages the invented PDF of a long report has.")

(defparameter *palimpsest-bench-data*
  (merge-pathnames "pdf/" (make-pathname :name nil :type nil :defaults *load-truename*))
  "The package's test data: its PDFs and pictures, only read.")

(defvar *palimpsest-bench-time* 0
  "When the phase being timed began, monotonic seconds.")

(defvar *palimpsest-bench-shown* '()
  "Each report or list shown on the editor's thread: (WHAT MS KIB).")

(defun palimpsest-bench-verdict (figure budget)
  "OVER when FIGURE is past BUDGET, else empty."
  (if (> figure budget) "  OVER" ""))

(defun palimpsest-bench-keys (label box ms-budget &key (p95-budget ms-budget) (kib-budget 64))
  "Print the keys timed in BOX under LABEL with their budgets: the slowest key
in MS-BUDGET, the 95th percentile in P95-BUDGET, KiB a key in KIB-BUDGET, and
no wait on the editor's thread."
  (destructuring-bind (&key count p95 max kib waits &allow-other-keys) (speed-summary (car box))
    (speed-report (format nil "palimpsest ~a" label) (car box))
    (format t "~&SPEED   budget: max ~d ms~a, p95 ~d ms~a, ~d KiB~a, no wait~a~@[ (only ~d keys)~]~%"
            ms-budget (palimpsest-bench-verdict max ms-budget) p95-budget (palimpsest-bench-verdict p95 p95-budget)
            kib-budget (palimpsest-bench-verdict kib kib-budget) (if waits "  OVER" "") (and (< count 3) count))))

(defun palimpsest-bench-pdf (saves pages)
  "An invented PDF of PAGES pages of 30 lines of text, saved SAVES times more,
each save writing one page's text again with every line changed and the
document's dates and producer: its octets."
  (let ((out (make-string-output-stream)) (at 0) (last-xref nil))
    (labels ((put (control &rest arguments)
               (let ((text (apply #'format nil control arguments)))
                 (incf at (length text))
                 (write-string text out)))
             (content (page save)
               (with-output-to-string (s)
                 (dotimes (line 30)
                   (format s "BT /F1 10 Tf 72 ~d Td (Kea Builders, page ~d, line ~d: ~d hours at ~d.~2,'0d) Tj ET~%"
                           (- 740 (* 22 line)) (1+ page) (1+ line) (+ line (* 3 save)) (+ 40 page save)
                           (mod (* 7 (+ line save)) 100)))))
             (save (objects)
               (let ((offsets '()))
                 (loop for (number . body) in objects
                       do (push (cons number at) offsets)
                          (put "~d 0 obj~%~a~%endobj~%" number body))
                 (let ((xref at))
                   (put "xref~%")
                   (when (null last-xref) (put "0 1~%0000000000 65535 f~c~c" #\Return #\Newline))
                   (loop for (number . offset) in (sort offsets #'< :key #'car)
                         do (put "~d 1~%~10,'0d 00000 n~c~c" number offset #\Return #\Newline))
                   (put "trailer~%<< /Size ~d /Root 1 0 R /Info 4 0 R~@[ /Prev ~d~] >>~%startxref~%~d~%%%EOF~%"
                        (+ 1001 pages) last-xref xref)
                   (setf last-xref xref))))
             (stream-body (text) (format nil "<< /Length ~d >>~%stream~%~a~%endstream" (length text) text))
             (info (save)
               (format nil "<< /Producer (~:[Kea Writer 1.0~;Kea Editor ~:*~d~]) /CreationDate (D:20260101090000) ~
                            /ModDate (D:202601~2,'0d~2,'0d0000) >>"
                       (and (plusp save) save) (1+ (mod save 12)) (1+ (mod save 28)))))
      (put "%PDF-1.7~%%~c~c~c~c~%" (code-char 226) (code-char 227) (code-char 207) (code-char 211))
      (save (append (list (cons 1 "<< /Type /Catalog /Pages 2 0 R >>")
                          (cons 2 (format nil "<< /Type /Pages /Kids [~{~d 0 R~^ ~}] /Count ~d >>"
                                          (loop for page below pages collect (+ 10 page)) pages))
                          (cons 3 "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>")
                          (cons 4 (info 0)))
                    (loop for page below pages
                          collect (cons (+ 10 page)
                                        (format nil "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources ~
                                                     << /Font << /F1 3 0 R >> >> /Contents ~d 0 R >>" (+ 1000 page))))
                    (loop for page below pages collect (cons (+ 1000 page) (stream-body (content page 0))))))
      (loop for k from 1 to saves
            do (save (list (cons (+ 1000 (mod k pages)) (stream-body (content (mod k pages) k))) (cons 4 (info k)))))
      (map '(simple-array (unsigned-byte 8) (*)) #'char-code (get-output-stream-string out)))))

(defun palimpsest-bench-write (path octets)
  "Write OCTETS as the new file PATH."
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
    (write-sequence octets out))
  path)

(defun palimpsest-bench-files (directory)
  "Make the files examined under DIRECTORY: the PDF of a long report,
long.pdf, and a directory pdfs/ holding a copy of each of the package's test
PDFs. Returns the path of the long one and of the directory."
  (let ((long (palimpsest-bench-write (namestring (merge-pathnames "long.pdf" directory))
                                      (palimpsest-bench-pdf *palimpsest-bench-saves* *palimpsest-bench-pages*)))
        (pdfs (ensure-directories-exist (merge-pathnames "pdfs/" directory))))
    (dolist (file (directory (merge-pathnames "*.pdf" *palimpsest-bench-data*)))
      (palimpsest-bench-write (namestring (merge-pathnames (file-namestring file) pdfs))
                              (tuatara.io:file-octets (namestring file))))
    (values long (namestring pdfs))))

(defun palimpsest-bench-running-p ()
  "True while any job runs."
  (some #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))

(defun palimpsest-bench-typing-p ()
  "True while any job runs, after the pause a person leaves between keys;
false at once when none does, so that the keys left go untimed and quickly."
  (and (palimpsest-bench-running-p) (progn (sleep 0.03) t)))

(defun palimpsest-bench-settle (test &optional (seconds 900))
  "Take in the jobs that end until TEST, a function of none, is true; SECONDS at
most. True when it came true."
  (loop with until = (+ (tuatara.bench::monotonic-seconds) seconds)
        until (funcall test)
        while (< (tuatara.bench::monotonic-seconds) until)
        do (sleep 0.005) (tuatara.runtime:take-in-jobs))
  (tuatara.runtime:take-in-jobs)
  (funcall test))

(defun palimpsest-bench-time-shown (name what)
  "Have the function NAME note in *PALIMPSEST-BENCH-SHOWN*, under WHAT, the
milliseconds and KiB each call takes."
  (sb-int:encapsulate name 'palimpsest-bench
                      (lambda (function &rest arguments)
                        (let ((t0 (tuatara.bench::monotonic-seconds)) (b0 (tuatara.bench::bytes-consed)))
                          (multiple-value-prog1 (apply function arguments)
                            (push (list what (speed-ms t0) (round (- (tuatara.bench::bytes-consed) b0) 1024))
                                  *palimpsest-bench-shown*))))))

(defun palimpsest-bench-part (what words)
  "Print the milliseconds and KiB of the calls noted under WHAT since the last
time, in WORDS, as a part of the key that made them, and forget them."
  (dolist (entry (reverse (remove what *palimpsest-bench-shown* :key #'first :test-not #'string=)))
    (format t "~&SPEED   of which ~a: ~,1f ms, ~:d KiB~%" words (second entry) (third entry)))
  (setf *palimpsest-bench-shown* (remove what *palimpsest-bench-shown* :key #'first :test #'string=)))

(defun palimpsest-bench-shown (what budget)
  "Print how long showing WHAT took on the editor's thread, and its KiB, against
BUDGET milliseconds."
  (dolist (entry (reverse (remove what *palimpsest-bench-shown* :key #'first :test-not #'string=)))
    (destructuring-bind (what ms kib) entry
      (format t "~&SPEED palimpsest ~a shown on the editor's thread: ~,1f ms, ~:d KiB; budget ~d ms~a~%"
              what ms kib budget (palimpsest-bench-verdict ms budget)))))

(defun palimpsest-bench-examined (label path box)
  "The steps examining the file at PATH as M-x palimpsest does, asked for in
the minibuffer, the key that starts it timed, then C-n and C-p typed while it
runs, timed into BOX; LABEL names it on the SPEED lines."
  (let ((start (list nil)))
    (append (list (format nil "M-x ~a RET" (typed-keys "palimpsest")) :wait (typed-keys path))
            (speed-key-steps '("RET") start)
            (list (lambda () (setf *palimpsest-bench-time* (tuatara.bench::monotonic-seconds))))
            (speed-key-steps (loop for k below 3000 collect (if (evenp k) "C-n" "C-p")) box
                             :collect nil :before #'palimpsest-bench-typing-p)
            (list (lambda ()
                    (palimpsest-bench-settle (lambda () (not (palimpsest-bench-running-p))))
                    (format t "~&SPEED palimpsest ~a examined in ~,1f s (the work shut in)~%" label
                            (/ (speed-ms *palimpsest-bench-time*) 1000))
                    (palimpsest-bench-keys (format nil "~a: the key starting it" label) start 16 :kib-budget 1024)
                    (palimpsest-bench-part "kind" "its kind told by its first octets")
                    (palimpsest-bench-part "buffer" "its report's buffer made and the job started")
                    (palimpsest-bench-keys (format nil "~a: keys while examined" label) box 16 :p95-budget 8)))
            (list :tick))))

(defun palimpsest-bench-report-moved (label)
  "The steps moving through the report shown, by lines, pages and to its end,
each key timed; LABEL names it on the SPEED lines."
  (let ((lines (list nil)) (pages (list nil)) (end (list nil)) (buttons (list nil)))
    (append (speed-key-steps (loop for k below 40 collect (if (evenp k) "C-n" "C-p")) lines)
            (speed-key-steps (loop for k below 20 collect (if (evenp k) "C-v" "M-v")) pages)
            (speed-key-steps (loop for k below 20 collect "TAB") buttons)
            (speed-key-steps '("M->" "M-<" "M->" "M-<") end)
            (list (lambda ()
                    (let ((buffer (tuatara.command:current-buffer)))
                      (format t "~&SPEED palimpsest ~a: ~a, ~:d lines, ~:d octets, ~:d links~%" label
                              (tuatara.buffer:buffer-name buffer) (tuatara.buffer:buffer-line-count buffer)
                              (tuatara:buffer-size buffer) (length (tuatara.buffer:buffer-local buffer :buttons))))
                    (palimpsest-bench-keys (format nil "~a, lines (C-n C-p)" label) lines 8)
                    (palimpsest-bench-keys (format nil "~a, pages (C-v M-v)" label) pages 8 :kib-budget 200)
                    (palimpsest-bench-keys (format nil "~a, links (TAB)" label) buttons 8)
                    (palimpsest-bench-keys (format nil "~a, ends (M-> M-<)" label) end 8 :kib-budget 200))))))

(defun palimpsest-bench-steps (long pdfs)
  "The steps of the session (RUN-KEYS) on LONG, the PDF of a long report, and
PDFS, a directory of PDFs, each phase printing its SPEED lines."
  (let ((long-keys (list nil)) (picture-keys (list nil)) (small-keys (list nil)) (compare-start (list nil))
        (compare-keys (list nil))
        (picture (namestring (merge-pathnames "thumbnail-large.jpg" *palimpsest-bench-data*)))
        (small (namestring (merge-pathnames "signed-qpdf.pdf" *palimpsest-bench-data*))))
    (append
     (list (lambda ()
             (palimpsest-bench-time-shown 'palimpsest::report-render "report")
             (palimpsest-bench-time-shown 'palimpsest::show-made-list "list")
             (palimpsest-bench-time-shown 'palimpsest::examinable-p "kind")
             (palimpsest-bench-time-shown 'palimpsest::palimpsest-buffer "buffer")
             (format t "~&SPEED palimpsest files: ~a (~:d saves, ~:d octets), ~:d PDFs in ~a~%"
                     long *palimpsest-bench-saves* (length (tuatara.io:file-octets long))
                     (length (directory (merge-pathnames "*.pdf" pdfs))) pdfs)))
     ;; a small PDF of the tests, a picture, and the PDF of a long report, each examined with keys typed meanwhile
     (palimpsest-bench-examined "a small PDF" small small-keys)
     (palimpsest-bench-report-moved "its report")
     (palimpsest-bench-examined "a JPEG" picture picture-keys)
     (palimpsest-bench-report-moved "its report")
     (palimpsest-bench-examined "a PDF of 200 saves" long long-keys)
     (list (lambda () (palimpsest-bench-shown "report" 16)))
     (palimpsest-bench-report-moved "its long report")
     ;; the directory of PDFs compared, keys typed meanwhile
     (list (format nil "M-x ~a RET" (typed-keys "palimpsest-compare-files")) :wait (typed-keys pdfs))
     (speed-key-steps '("RET") compare-start)
     (list (lambda () (setf *palimpsest-bench-time* (tuatara.bench::monotonic-seconds))))
     (speed-key-steps (loop for k below 20000 collect (if (evenp k) "C-n" "C-p")) compare-keys
                      :collect nil :before #'palimpsest-bench-typing-p)
     (list (lambda ()
             (palimpsest-bench-settle (lambda () (not (palimpsest-bench-running-p))))
             (format t "~&SPEED palimpsest ~:d PDFs compared in ~,1f s (each read shut in)~%"
                     (length (directory (merge-pathnames "*.pdf" pdfs))) (/ (speed-ms *palimpsest-bench-time*) 1000))
             (palimpsest-bench-keys "compare: the key starting it" compare-start 16 :kib-budget 1024)
             (palimpsest-bench-keys "compare: keys while compared" compare-keys 16 :p95-budget 8)
             (palimpsest-bench-shown "list" 16))
           :tick)
     (palimpsest-bench-report-moved "the list compared")
     ;; the processor at rest, the reports and the list open
     (list (lambda ()
             (sb-int:unencapsulate 'palimpsest::report-render 'palimpsest-bench)
             (sb-int:unencapsulate 'palimpsest::show-made-list 'palimpsest-bench)
             (sb-int:unencapsulate 'palimpsest::examinable-p 'palimpsest-bench)
             (sb-int:unencapsulate 'palimpsest::palimpsest-buffer 'palimpsest-bench)
             (palimpsest-bench-settle (lambda () (not (palimpsest-bench-running-p))))
             (sleep 2)
             (multiple-value-bind (rows total) (speed-cpu-at-rest 10)
               (format t "~&SPEED palimpsest at rest over 10 s: ~,2f % of a processor~a~%" total
                       (palimpsest-bench-verdict total 0))
               (loop for (name tid percent) in rows repeat 8
                     do (format t "~&SPEED   ~a (~d) ~,2f %~%" name tid percent))))))))

(let ((*print-right-margin* 100000))
  (handler-bind ((error (lambda (condition)
                          (format t "~&SPEED palimpsest failed: ~a~%" condition)
                          (dolist (line (uiop:split-string
                                         (with-output-to-string (out)
                                           (sb-debug:print-backtrace :count 25 :stream out :emergency-best-effort t))
                                         :separator '(#\Newline)))
                            (format t "~&SPEED   ~a~%" line)))))
    (with-test-directory (directory)
      (multiple-value-bind (long pdfs) (palimpsest-bench-files directory)
        (run-keys (palimpsest-bench-steps long pdfs)
                  :text (format nil "~{Line ~d of a scratch text~%~}" (loop for k from 1 to 2000 collect k))
                  :width 120 :height 50 :keep-history nil)))))
