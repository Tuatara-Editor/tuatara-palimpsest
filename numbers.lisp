;;;; numbers.lisp --- The middle of a list of numbers, and the kth least of them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Many checks judge a measure by the middle of its values on a page, where a
;;;; mean would follow the few odd ones. The values are put in order only as far
;;;; as the middle needs, in place, with no list sorted.

(in-package #:palimpsest)

(declaim (inline nth-least))
(defun nth-least (values count k)
  "The Kth least (from 0) of the first COUNT numbers of VALUES, a vector,
found by setting them in order in place as far as it needs: VALUES's first
COUNT are left in another order."
  (declare (type vector values) (type fixnum count k))
  (let ((low 0) (high (1- count)))
    (declare (type fixnum low high))
    (loop
      (when (>= low high) (return (aref values k)))
      (let ((pivot (aref values (ash (+ low high) -1))) (i low) (j high))
        (declare (type fixnum i j))
        (loop while (<= i j)
              do (loop while (< (aref values i) pivot) do (incf i))
                 (loop while (> (aref values j) pivot) do (decf j))
                 (when (<= i j)
                   (rotatef (aref values i) (aref values j))
                   (incf i) (decf j)))
        (cond ((<= k j) (setf high j))
              ((>= k i) (setf low i))
              (t (return (aref values k))))))))

(defun median-of (values &key (even :upper))
  "The middle of VALUES, a list of numbers: of an even count, the upper of
the two middle ones, or with EVEN :mean, halfway between them; NIL for
none."
  (let ((count (length values)))
    (declare (type fixnum count))
    (flet ((middle (vector)
             (declare (type simple-vector vector))
             (let* ((k (floor count 2)) (upper (nth-least vector count k)))
               (if (or (oddp count) (eq even :upper))
                   upper
                   ;; the lower middle is the greatest of those the selection left before the upper one
                   (/ (+ upper (loop for i below k maximize (svref vector i))) 2)))))
      (cond ((zerop count) nil)
            ((<= count 4096)
             (let ((vector (make-array count)))
               (declare (dynamic-extent vector))
               (middle (replace vector values))))
            (t (middle (replace (make-array count) values)))))))
