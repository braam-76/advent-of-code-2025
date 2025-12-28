;; https://adventofcode.com/2025/day/1#part2

(defpackage :aoc-day-1/part-2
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
                          (t 0)))
             (old-position position)
             (new-raw-position (+ position delta)))

        ;; Count how many times we hit 0 during the rotation
        ;; The dial goes through positions:
        ;;
        ;; 1) if delta > 0, then old, old + 1, old + 2 ..., new
        ;; 2) if delta < 0, then old, old - 1, old - 2 ..., new
        ;;
        ;;We want count of numbers = 0 (mod 100) in that range

        (if (> delta 0)
            ;; Moving right
            (incf zero-count (- (floor new-raw-position 100) (floor old-position 100)))
            ;; Moving left
            (incf zero-count (- (ceiling old-position 100) (ceiling new-raw-position 100))))

        ;; Update position
        (setq position (mod new-raw-position 100))))

    zero-count))
