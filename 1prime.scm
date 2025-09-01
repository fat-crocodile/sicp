
; #t if a divides b
(define (divides? a b)
    (= 0 (remainder b a))
    )

(define (smallest-divisor n)
    (define (iter a)
        (cond 
            ((< n (* a a)) n)
            ((divides? a n) a) 
            (else (iter (+ a 1)))
        )
    )
    (iter 2)
)

(define (prime? n)
    (= n (smallest-divisor n))
    )


(define (smallest-divisor2 n)
    (define (next a) (if (= 2 a) 3 (+ a 2)))
    (define (iter a)
        (cond 
            ((< n (* a a)) n)
            ((divides? a n) a) 
            (else (iter (next a)))
        )
    )
    (iter 2)
)


(define (prime2? n)
    (= n (smallest-divisor2 n))
    )


(define (print-primes n)
    (define (print a)
        (display a)
        (display " "))
    (define (iter a)
        (if (prime? a) (print a))
        (if (< a n) (iter (+ a 1))) 
        )

    (iter 2)
    )

(define (exp-mod x n m)
    (define (even? a) (= 0 (remainder a 2)))
    (define (mod a) (remainder a m))
    (cond
        ((= n 0) 1)
        ((even? n) (exp-mod (mod (* x x)) (/ n 2) m))
        (else (mod (* x (exp-mod x (- n 1) m)))
            ) 
        )
    )

(define (fermat-prime? n)
    (define (test a)
        (= a (exp-mod a n n)) 
        )
    (define (iter k)
        (if (= k 0) #t
            (if (test (+ 1 (random n))) (iter (- k 1)) #f))
        )
    (iter 100)
    )

(define (fermat-prime2? n)
    (define (test a)
        (= 1 (exp-mod a (- n 1) n)) 
        )
    (define (iter k)
        (if (= k 0) #t
            (if (test (+ 1 (random n))) (iter (- k 1)) #f))
        )
    (iter 100)
    )    

(define (rabin-test a n)
    (define (even? a) (= 0 (remainder a 2)))
    (define (odd-part a)
            (if (even? a) (odd-part (/ a 2)) a)
        )
    (define (even-part a)
            (if (even? a) (+ 1 (even-part (/ a 2))) 0)
        )
    (define (mod a) (remainder a n))

    (define (iter a c)
        (define b (mod (* a a)))
        (cond 
            ((= 0 c) (= a 1))
            ((= a 1) #t)
            ((= a (- n 1)) #t)
            ((= b 1) #f)
            (else (iter b (- c 1)))
            )
        )
    (iter 
        (exp-mod a (odd-part (- n 1)) n) 
        (even-part (- n 1))
        )
    )

(define (rabin-prime? n)
    (define (iter k)
        (if (= k 0) #t
            (if (rabin-test (+ 1 (random (- n 1))) n) (iter (- k 1)) #f))
        )
    (iter 100)
    )


(define (pair a b)
    (cons a (cons b '()))
    )


(define (find-prime f n)
    (define (iter n start)
        (if (f n) 
            (pair n (- (cpu-time) start)) 
            (iter (+ 1 n) start)
            )
        )

    (iter n (cpu-time))
    )