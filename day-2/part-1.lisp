;; https://adventofcode.com/2025/day/2

(defpackage :aoc-day-2/part-1
  (:use :cl :uiop/filesystem :split-sequence))

(defun int-range-cons (str-range)
  "Turns string range \"number-number\" to (cons number number)"
  (let ((range (split-sequence:split-sequence #\- str-range)))
    (cons (parse-integer (first range))
          (parse-integer (second range)))))

(defun split-in-half (str)
  (let* ((len         (length str))
         (split-point (floor len 2)))
    (cons (subseq str 0 split-point)
          (subseq str split-point))))

(defun find-illegal-id (range)
  "Finds all ID's than follows that pattern:
   - 1212 (12 == 12) -> illegal
   - 1234 (12 != 34) -> skips, as it is legal"

  (loop for n from (car range) to (cdr range)
        for str    = (write-to-string n)
        for halves = (split-in-half str)
        when (string-equal (car halves)
                           (cdr halves))
        collect n))

(defun flatten (lst)
  (cond ((null lst) nil)
        ((atom lst) (list lst))
        (t          (mapcan #'flatten lst))))

(defun solve (filename)
  (let* ((input  (uiop:read-file-string filename))
         (ranges (mapcar #'int-range-cons (split-sequence:split-sequence #\, input))))

    (reduce #'+ (flatten (mapcar #'find-illegal-id ranges)))))
