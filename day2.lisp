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

(defun main ()
  (let ((stations (get-stations "inputs/day2.txt")))
    (format t "~a" stations)
    (terpri)
    (format t "~d" (calc-steps stations))
    (terpri)))

(main)
