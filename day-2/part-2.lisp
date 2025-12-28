;; https://adventofcode.com/2025/day/2

(defpackage :aoc-day-2/part-1
  (:use :cl :uiop/filesystem :split-sequence))

(defun int-range-cons (str-range)
  "Turns string range \"number-number\" to (cons number number)"
  (let ((range (split-sequence:split-sequence #\- str-range)))
    (cons (parse-integer (first range))
          (parse-integer (second range)))))

(defun split-by-step (str step)
  "Split a string by taking characters with the given step size."
  (loop for i from 0 below (length str) by step
        collect (subseq str i (min (+ i step) (length str)))))

(defun repeated-sequence-p (str)
  "Check if a string is made of some sequence repeated at least twice."
  (let ((len (length str)))
    ;; Check all possible substring lengths from 1 to half the length
    (loop for sublen from 1 to (floor len 2)
          when (zerop (mod len sublen))
          do (let ((substr (subseq str 0 sublen))
                   (repeats (/ len sublen)))
               (when (loop for i from 1 below repeats
                           always (string= substr
                                          (subseq str (* i sublen) (* (1+ i) sublen))))
                 (return-from repeated-sequence-p t))))
    nil))

(defun find-illegal-id-extended (range)
  "Finds illegal id's if it is made only of some sequence
of digits repeated at least twice. So,
    - 12341234    (1234 two times),
    - 123123123   (123 three times),
    - 1212121212  (12 five times),
    - and 1111111 (1 seven times)
are all invalid IDs."
  (loop for n from (car range) to (cdr range)
        for str = (write-to-string n)
        when (repeated-sequence-p str)
        collect n))

(defun flatten (lst)
  (cond ((null lst) nil)
        ((atom lst) (list lst))
        (t          (mapcan #'flatten lst))))

(defun solve (filename)
  (let* ((input  (uiop:read-file-string filename))
         (ranges (mapcar #'int-range-cons (split-sequence:split-sequence #\, input))))

    (reduce #'+ (flatten (mapcar #'find-illegal-id-extended ranges)))))
