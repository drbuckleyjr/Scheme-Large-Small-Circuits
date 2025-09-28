;; language: Scheme
;; file: Brent.scm
;; export: all
;; revised: 4 Jun 2018 @ 7:50PM

(define avg
  (lambda (n k)
    (letrec ((a (rho n)))
      (display a)
      (newline)
      (cond ((> k 1) (avg n (- k 1)))
            (else break)))))
    

(define rho ;; front-end, and test for factor of 2
  (lambda (n)
    (cond
      ((= (remainder n 2) 0) 2)
      (else (f1 n)))))


(define f1 ;; setup variables
  (lambda (n)
    (random-seed (time-second (current-time)))
    (let* ((y (random n)) (c (+ (random (- n 1)) 1))
           (m 1900) (g 1) (r 1) (q 1) (x y) (k 0))
      (f2 n y c m g r q x k))))


(define f2 ;; outer while loop of Brent method
  (lambda (n y c m g r q x k)
    (letrec* ((newy2 (f3 n y c r))
              (newg2 (f4 n newy2 c m g r q x newy2 0)))
      (cond
        ((= newg2 1) (f2 n newy2 c m 1 (* r 2) q newy2 0))
        (else newg2)))))


(define f3 ;; outer for loop
  (lambda (n y c w)
    (letrec ((newy3 (remainder (+ (remainder (* y y) n) c) n)))
      (cond
        ((> w 0) (f3 n newy3 c (- w 1)))
        (else y)))))


(define f4 ;; inner while loop
  (lambda (n y c m g r q x ys k)
    (cond 
      ((< k r)
         (letrec* ((temp (f5 n y c q x (min m (- r k))))
                   (newy4 (car temp))
                   (newq4 (cadr temp))
                   (newg4 (gcd n newq4)))
           (cond
             ((= newg4 1) (f4 n newy4 c m 1 r newq4 x newy4 (+ k m)))
             ((= newg4 n) (f6 n ys c x 1))
             (else newg4)))) ;; returns a new g, even when g=n
      (else (f2 n y c m 1 (* r 2) q y k))))) 


(define f5 ;; inner for loop
  (lambda (n y c q x z)
    (letrec* ((newy5 (remainder (+ (remainder (* y y) n) c) n))
              (newq5 (remainder (* q (abs (- x newy5))) n)))
      (cond ((> z 0) (f5 n newy5 c newq5 x (- z 1)))
            (else (list y q)))))) ;; returns new y, q


(define f6 ;; last attempt
  (lambda (n ys c x g)
    (letrec* ((newys6 (remainder (+ (remainder (* ys ys) n) c) n))
              (newg6  (gcd (abs (- x ys)) n)))
      (cond ((= newg6 1) (f6 n newys6 c x newg6))
            (else newg6)))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Each of the composite numbers below is a product of two primes.
;; rho attempts to factor the composite and, if successful, returns
;; the factor found in the time stated. Because the random numbers
;; cause significant variation in execution time, the time is averaged
;; over ten trials.
;;
;;
;; (time (avg 1524157897241274137 10)) 
;; avg returned 1234567891 Tavg = 21 mSec/8 mSec
;;
;; (time (avg 15241578784264594783019 10)) 
;; 123456789133 Tavg = 309 mSec/10 mSec
;;
;; (time (avg 1524157878120286641257527 10)) 
;; 1234567891253 Tavg = 1.18 Sec/16 mSec
;;
;; (time (avg 152415787807608911075089157 10)) 
;; 12345678912383 Tavg = 3.8 Sec/35 mSec
;;
;; (time (avg 15241578780677434318061334559 10)) 
;; 123456789123487 Tavg = 11.3 Sec/15 mSec
;;
;; (time (avg 1524157878067407629339717653007 10)) 
;; 1234567891234577 Tavg = 35.9 Sec/16 mSec
;;
;; (time (avg 125339984708521865560332401639447 10)) 
;; 422650073734453 Tavg = 36.7 Sec/25 mSec
;;
;; (time (avg 152415787806737799971032802318399 10)) 
;; 12345678912345721 Tavg = 89 Sec/23 mSec
;;
;; (time (avg 15241578780673695058832363293403647 10)) 
;; 123456789123456823 Tavg = 308 Sec/30 mSec
;;
;; (time (avg 990099009900990099009900990099009901 10)) 
;; 1369778187490592461 Tavg = 1016 Sec/35 mSec
;;
;; (time (avg 27466075376377304445863507521904957621 10)) 
;; 5240808656722481737 Tavg = 3214 Sec/45 mSec
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;