;; revised: 4 Jun 2018 @ 11:42AM
;; language: Scheme

;; module(Pollard.scm)
;; export([rho/1])

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; $ cd Applications/Sources/Scheme
;; $ scheme
;; > (load "Pollard.scm")
;; > (time (rho ... ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define f
  (lambda (x r n)
    (remainder (+ (* x x) r) n)))

(define rho
  (lambda (n)
    (let* ((r 7) (a 2) (x (f a r n)) (y (f x r n)))
      (rho1 n r x y))))

(define rho1
  (lambda (n r x y)
    (letrec ((newx (f x r n))
             (newy (f (f y r n) r n))
             (z (gcd n (abs (- x y)))))
      (cond ((= z 1) (rho1 n r newx newy))
            ((and (< 1 z) (< z n)) z)
            (else (display "error"))))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Each of the composite numbers below is a product of two primes.
;; rho attempts to factor the composite and, if successful, returns
;; the factor found in the time stated.
;;
;;
;; (time (rho 1524157897241274137)) 
;; rho returned 1234567891 T = 57 mSec/8 mSec
;;
;; (time (rho 15241578784264594783019)) 
;; 123456789133 T = 0.689 Sec/10 mSec
;;
;; (time (rho 1524157878120286641257527)) 
;; 1234567891253 T = 1.42 Sec/16 mSec
;;
;; (time (rho 152415787807608911075089157)) 
;; 12345678912383 T = 14.89 Sec/35 mSec
;;
;; (time (rho 125339984708521865560332401639447)) 
;; 422650073734453 T = 27.4 Sec/25 mSec
;;
;; (time (rho 15241578780677434318061334559)) 
;; 123456789123487 T = 78.79 Sec/15 mSec
;;
;; (time (rho 1524157878067407629339717653007)) 
;; 1234567891234577 T = 101.58 Sec/16 mSec
;;
;; (time (rho 152415787806737799971032802318399)) 
;; 12345678912345721 T = 212.2 Sec/23 mSec
;;
;; (time (rho 990099009900990099009900990099009901)) 
;; 1369778187490592461 T = 224.4 Sec/35 mSec
;;
;; (time (rho 15241578780673695058832363293403647)) 
;; 123456789123456823 T = ____ Sec/30 mSec
;;
;; (time (rho 27466075376377304445863507521904957621)) 
;; 5240808656722481737 T = ____ Sec ~ 2.5 hrs/45 mSec
;;
;; (time (rho 1559027011172538933323585217654364942156520123520216566031880529)) 
;; 5240808656722481737 ~ 5 hrs/11 Sec
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
