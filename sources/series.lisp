(in-package :om)

;==================================================

(defun collatz (x)
  "Collatz sequence starting from X (ends with 1)."

  (loop collect x into list
        if (= x 1)
        return list
        do (setf x (if (evenp x) (/ x 2) (1+ (* x 3)))))

)

(defun 0&natural-ser (x)
  "List of integers 0..X."

  (loop for i to x
        collect i)

)

(defun interpole2 (list-x list-y x-min x-max nbsamples)
  "Linear interpolation of the points LIST-X, LIST-Y: NBSAMPLES values from X-MIN to X-MAX."
  (if (= 1 nbsamples) (list (x-transfer (mat-trans (list list-x list-y)) (+ x-min (/ (- x-max x-min) 2))))
  (let ((step (/ (- x-max x-min) (1- nbsamples))))
    (loop with x = (pop list-x) and xx = (pop list-x) 
          and y = (pop list-y) and yy = (pop list-y)
          with x-index = x-min
          with s-index = 0
          while (and xx  (< s-index nbsamples))
          if (and (>= x-index x) (<= x-index xx))
          collect (linear-interpol x xx y yy x-index)
          and do (setf x-index (+ x-min (* (incf s-index) step)))
          else do (setf x xx xx (pop list-x) y yy yy (pop list-y))))))
;;; Liczby pierwsze (15.12.2026) - prime? z OM 8 zwraca nil dla kazdej liczby powyzej 9973
;;; (dzieli przez 1 z tablicy *prime-numbers*) i t dla 1.

(defun prime-number-p (n)   ; ukryj
  "T when the integer N is prime: trial division by 2, 3 and 6k +/- 1 up to sqrt(N)."
  (cond ((< n 2) nil)
        ((< n 4) t)
        ((or (zerop (mod n 2)) (zerop (mod n 3))) nil)
        (t (loop for d from 5 to (isqrt n) by 6
                 never (or (zerop (mod n d))
                           (zerop (mod n (+ d 2))))))))

(defmethod! prime-p ((n t))
  :icon 9114
  :initvals '(19997)
  :indoc '("an integer or a list of integers")
  :outdoc '("t when prime, nil otherwise")
  :doc "Tests whether <n> is a prime number (trial division up to the square root of <n>, any size).
A list gives a list of results. 0, 1, negative numbers and non-integers - nil.
Unlike prime? of OM 8, which gives nil for every number above 9973 and t for 1."
  (if (listp n)
      (mapcar #'(lambda (x) (and (integerp x) (prime-number-p x))) n)
      (and (integerp n) (prime-number-p n))))

(defun prime-p-test ()   ; ukryj
  "prime-p: 2262 primes up to 20000, small cases, numbers above 9973, a list, agreement with plain trial division."
  (let* ((checks
          (list
           (list "2262 primes in 1..20000" (= (loop for n from 1 to 20000 count (prime-p n)) 2262))
           (list "small cases" (equal (prime-p '(0 1 2 3 4 5 9 25 49 97)) '(nil nil t t nil t nil nil nil t)))
           (list "above 9973" (and (prime-p 10007) (prime-p 19997) (not (prime-p 10001)) (prime-p 104729)))
           (list "negative and non-integer" (and (not (prime-p -7)) (not (prime-p 7.0)) (not (prime-p 7/2))))
           (list "agreement with plain trial division 1..5000"
                 (loop for n from 1 to 5000
                       always (eq (prime-p n)
                                  (and (> n 1) (loop for d from 2 to (isqrt n) never (zerop (mod n d)))))))))
         (bad (loop for (name ok) in checks unless ok collect name)))
    (om-print (if bad (format nil "ERROR in: ~{~a~^, ~}" bad) "OK") "prime-p-test:")
    (null bad)))
