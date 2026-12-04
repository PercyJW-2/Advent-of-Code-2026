#!/usr/bin/sbcl --script
(require :uiop)

(defun parse-input (filename)
  (loop for str in (uiop:read-file-lines filename)
        collect (loop for c across str
              collect (position c ".#"))))

(defun is-square (x y size field)
  (= 1
     (nth x (nth y field))
     (nth x (nth (+ y size) field))
     (nth (+ x size) (nth (+ y size) field))
     (nth (+ x size) (nth y field))))

(defun max-possible-square-size (x y field)
  (let* ((width (length field))
         (height (length (first field)))
         (pos-wdh (- width x))
         (pos-hgt (- height y)))
    (if (< pos-wdh pos-hgt)
        pos-wdh
        pos-hgt)))

(defun count-pos (x y field)
  (if (= 1 (nth x (nth y field)))
      (loop for i from 1 below (max-possible-square-size x y field)
            count (is-square x y i field))
      0))

(defun search-squares (field)
  (loop for x below (length field)
        sum (loop for y below (length (nth x field))
                  sum (count-pos x y field))))

(defun main ()
  (let ((input (parse-input "inputs/day3.txt")))
    (if (some (lambda (row) (member nil row)) input)
        (format t "Invalid Input~%")
        (format t "~d~%" (search-squares input)))))

(main)
