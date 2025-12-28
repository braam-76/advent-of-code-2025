;; https://adventofcode.com/2025/day/1

(defpackage :aoc-day-1/part-1
  (:use :uiop/filesystem))

;; From "L100" makes cons list ("L" . "100")
(defun direction-and-value (line)
  (cons (subseq line 0 1)
        (subseq line 1)))

(defun solve (filename)
  (let ((lines (mapcar #'direction-and-value (uiop:read-file-lines filename)))
        (position 50) ; starts from 50
        (zero-count 0))

    (dolist (line lines)
      (let* ((direction (car line))
             (val (parse-integer (cdr line)))
             (delta (cond ((string-equal direction "L") (- val))
                          ((string-equal direction "R") val)
                          (t 0))))

        ;; Update position of dial (keeping from 0 to 99)
        (setq position (mod (+ position delta) 100))

        ;; is it 0?
        (when (= position 0)
          (incf zero-count))))
    zero-count))
