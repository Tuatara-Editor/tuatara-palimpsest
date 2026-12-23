;;;; palimpsest.lisp --- The palimpsest package: a PDF's saves taken apart, and the signs of its editing found.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;; Needs: Tuatara 0.90.73
;;;;
;;;; One line in the init file loads it: (load-package "palimpsest").

(defpackage #:palimpsest
  (:use #:cl #:tuatara)
  (:documentation "A PDF's saves, from the first to the last, and every sign of its editing, read from its
octets alone."))

(in-package #:palimpsest)

(declare-package-needs
 '("bwrap" "shuts in the examination of each file and the programs that read its pictures" :required t
   :install "install bubblewrap")
 '(("magick" "convert-im6.q16" "convert-im6.q16hdri" "gm") "turns the pictures of scanned pages into pixels"
   :install "install ImageMagick or GraphicsMagick")
 '("pdftoppm" "reads fax (CCITT) and JBIG2 pictures and draws pages round white shapes over text"
   :install "install poppler-utils (poppler)"))

(dolist (file '("numbers" "groups" "pdf" "shut-in" "content" "covers" "findings" "metadata" "producers" "structure"
                "page-checks" "objects" "signatures" "widths" "pixels" "marks" "unlike" "off-line"
                "scans" "copies" "word-findings" "scan-findings" "pieces" "turned" "local" "resolution" "methods"
                "jpeg" "credentials" "generated" "copied" "layers" "chat" "figures" "reference" "picture" "dates"
                "header" "report" "draw" "shapes" "repeats" "checks" "install"))
  (load-package-file (format nil "~a.lisp" file)))
