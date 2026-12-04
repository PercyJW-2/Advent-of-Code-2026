#!/usr/bin/sbcl --script
(require :uiop)

(defun parse-input (filename)
  (loop for str in (uiop:read-file-lines filename)
        collect (loop for c across str
              collect (position c ".#"))))

(defun get-cell-val (x y field)
  (when (and (>= x 0) (>= y 0))
    (let ((row (nth x field)))
      (when row
        (nth y row)))))

(defun is-square (x y a b field)
  (flet ((one-p (cx cy) (eql 1 (get-cell-val cx cy field))))
    (and (one-p x y)
         (one-p (+ x a) (+ y b))
         (one-p (+ x a (- b)) (+ y b a))
         (one-p (- x b) (+ y a)))))

(defun count-pos (x y field)
  (let ((limit (max (length field) (length (first field)))))
    (if (eql 1 (get-cell-val x y field))
        (loop for a from 1 below limit
              sum (loop for b from 0 below limit
                        count (is-square x y a b field)))
        0)))

(defun count-pos-part1 (x y field)
  (let ((limit (max (length field) (length (first field)))))
    (if (eql 1 (get-cell-val x y field))
        (loop for a from 1 below limit
              count (is-square x y a 0 field))
        0)))

(defun search-squares (field)
  (loop for x from 0
        for row in field
        sum (loop for y below (length row)
                  sum (count-pos x y field))))

(defun search-squares-part1 (field)
  (loop for x from 0
        for row in field
        sum (loop for y below (length row)
                  sum (count-pos-part1 x y field))))

(defun main ()
  (let ((input (parse-input "inputs/day3.txt")))
    (if (some (lambda (row) (member nil row)) input)
        (format t "Invalid Input~%")
        (format t "~d~%~d~%" (search-squares-part1 input) (search-squares input)))))

(main)
