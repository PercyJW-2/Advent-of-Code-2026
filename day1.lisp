#!/usr/bin/sbcl --script
(require :uiop)

(defun get-file (filename)
  (with-open-file (stream filename)
    (loop for line = (read-line stream nil)
          while line
          collect line)))

(defun count-entries (input)
  (let ((h (make-hash-table)))
    (dolist (w input h)
      (incf (gethash w h 0)))))

(defun hash-to-list (h)
  (let ((result nil))
    (maphash (lambda (k v) (push (cons k v) result)) h)
    result))

(let* ((input (get-file "inputs/day1.txt"))
       (input_nums (mapcar #'parse-integer input))
       (input_counted (hash-to-list (count-entries input_nums)))
       (sorted_input (sort input_counted #'> :key #'cdr)))
  (format t "~D" (reduce #'*
                         (mapcar #'car
                                 (subseq sorted_input 0 3))))
  (terpri)
  (format t "~D" (reduce #'*
                         (mapcar #'car
                                 (subseq (reverse sorted_input) 0 3)))))

(terpri)
(exit)
