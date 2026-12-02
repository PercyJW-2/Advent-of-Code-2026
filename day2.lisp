#!/usr/bin/sbcl --script
(require :uiop)

(defun get-stations (filename)
  (loop for c across (car (uiop:read-file-lines filename))
        for matched = (case c
                        (#\r 0)
                        (#\o 1)
                        (#\y 2)
                        (#\g 3)
                        (#\b 4)
                        (#\v 5))
        when matched
          collect matched))

(defun calc-steps (stations)
  (cdr (reduce (lambda (acc x)
                 (destructuring-bind (prev . result) acc
                   (if (<= x prev)
                     (cons x (+ result (- 6 (- prev x))))
                     (cons x (+ result (- x prev))))))
               stations
               :initial-value (cons 0 0))))

(defun distance-maxxing (stations)
  (let ((station0 (count 0 stations))
        (station1 (count 1 stations))
        (station2 (count 2 stations))
        (station3 (count 3 stations))
        (station4 (count 4 stations))
        (station5 (count 5 stations)))
    (- (* 6 (+ station0 station1 station2 station3 station4 station5)) 5)))

(defun main ()
  (let ((stations (get-stations "inputs/day2.txt")))
    (format t "~a" stations)
    (terpri)
    (format t "~d" (calc-steps stations))
    (terpri)
    (format t "~d" (distance-maxxing stations))
    (terpri)))

(main)
