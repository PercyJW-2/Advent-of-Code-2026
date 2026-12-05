#!/usr/bin/sbcl --script
(require :uiop)

; colors: roygbv

(defun read-input (filename)
  (loop for str in (uiop:read-file-lines filename)
        collect (loop for c across str
                      collect (position c "roygbv?"))))

(defun length-ok-p (vec n)
  (let ((seen (make-array n :initial-element nil)))
    (loop for a across vec
          for r = 0 then (if (= (1+ r) n) 0 (1+ r))
          always (or (= a 6)
                     (let ((s (svref seen r)))
                       (if s
                           (= s a)
                           (progn (setf (svref seen r) a) t)))))))

(defun search-pattern-len (input)
  (let* ((vec (coerce input 'simple-vector))
         (len (length vec)))
    (loop for n from 1 to (max 1 len)
          when (length-ok-p vec n)
            return n)))
(defun main ()
  (let* ((inputs (read-input "inputs/day4.txt"))
         (operations (loop for input in inputs
                           sum (search-pattern-len input)))
         (long-input (apply #'append inputs))
         (long-input-ops (search-pattern-len long-input)))
    (format t "~d~%~d~%" operations long-input-ops)))

(main)

