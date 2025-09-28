;; revised: 04-01-2015 @ 7:30AM
;; language: Scheme

;; module(fact.scm)
;; export([rho/1, rho1/3])

(define f
  (lambda (x r n)
    (remainder (+ (* x x) r) n)))

(define rho
  (lambda (n)
    (let ((r 7) (a 2))
      (rho1 n r a))))

(define rho1
  (lambda (n r a)
    (let* ((x (f a r n))
           (y (f x r n)))
      (rho2 n r x y))))

(define rho2
  (lambda (n r x y)
    (letrec ((newx (f x r n))
             (newy (f (f y r n) r n))
             (z (gcd n (abs (- x y)))))
      (cond ((eq? z 1) (rho2 n r newx newy))
            ((and (> z 1) (< z n)) z)
            (else (display "error"))))))

;; (time (rho 1112470797641561909)) K = 21

;; (time (rho 125339984708521865560332401639447)) K = 36

;; (time (rho 990099009900990099009900990099009901)) K = 37

;; (time (rho 1559027011172538933323585217654364942156520123520216566031880529)) T = 10H
