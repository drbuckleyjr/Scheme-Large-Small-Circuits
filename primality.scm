;; revised: 03-26-2014 @ 9:30am PDT
;; language: Scheme

;; module(primality).
;; export([is_prime/1]).

(define even
  (lambda (n)
    (eq? (remainder n 2) 0)))

(define odd
  (lambda (n)
    (eq? (remainder n 2) 1)))

(define is_prime
  (lambda (n)
    (cond
      ((eq? n 1) #f)
      ((eq? n 2) #t)
      ((eq? n 3) #t)
      ((and (> n 3) (even n)) #f)
      ((< n 341550071728321) (is_mr_prime n (deterministic_witnesses n)))
      (else (is_mr_prime n (random_witnesses n 20))))))

(define deterministic_witnesses
  (lambda (n)
    (cond
      ((< n 1373653)         (list 2 3))
      ((< n 9080191)         (list 31 73))
      ((< n 25326001)        (list 2 3 5))
      ((< n 3215031751)      (list 2 3 5 7))
      ((< n 4759123141)      (list 2 7 61))
      ((< n 1122004669633)   (list 2 13 23 1662803))
      ((< n 2152302898747)   (list 2 3 5 7 11))
      ((< n 3474749660383)   (list 2 3 5 7 11 13))
      (else                  (list 2 3 5 7 11 13 17)))))

(define random_witnesses
  (lambda (n k)
    (letrec ((

(define find_ds
  (lambda (n, l)

(define is_mr_prime
  (lambda (n As)
  	(if (and (> n 2) (odd n))
  	  (let* ((find_ds n)

(define outer_loop
  (lambda (n, As, d, s)

(define inner_loop
  (lambda (base, n loop, s)