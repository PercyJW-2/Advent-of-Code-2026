#!/usr/bin/sbcl --script
(require :uiop)

; colors: roygbv

(defun read-input (filename)
  (loop for str in (uiop:read-file-lines filename)
        collect (loop for c across str
                      collect (position c "roygbv?"))))

(defun expand-pattern (pattern len)
  (let ((circ (copy-list pattern)))
    (setf (cdr (last circ)) circ)
    (loop repeat len collect (pop circ))))

(defun compare-pat (input pattern)
  (let ((exp-pat (expand-pattern pattern (length input))))
    (loop for a in input
          for b in exp-pat
          always (or (= a 6) (= a b)))))

(defun next-pattern (pattern)
  (let ((result (reverse pattern)))
    (loop for cell on result
          do (if (< (car cell) 5)
                 (progn (incf (car cell))
                        (return-from next-pattern (nreverse result)))
                 (setf (car cell) 0)))
    (cons 0 (nreverse result))))

(defun search-pattern-len (input)
  (loop for p = '(0) then (next-pattern p)
        when (compare-pat input p)
          return (length p)))

(defun main ()
  (let* ((inputs (read-input "inputs/day4.txt"))
         (operations (loop for input in inputs
                           sum (search-pattern-len input)))
         (long-input (apply #'append inputs))
         (long-input-ops (search-pattern-len long-input)))
    (format t "~d~%~d~%" operations long-input-ops)))

(main)

