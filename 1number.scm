
; факториал

(define (factorial n)
    (if (= n 0) 1
        (* n (factorial (- n 1)))
        )
    )

(define (factorial2 n)
    (define (iter c res)
        (if (> c n) 
            res 
            (iter (+ c 1) (* res c)))
        )
    (iter 1 1)
    )

; Аккерман

(define (A x y)
    (cond 
        ((= y 0) 0)
        ((= x 0) (* 2 y))
        ((= y 1) 2)
        (else (A (- x 1) (A x (- y 1))))
        )
    )

; синус

(define (sin x)
    (define (cube x) (* x x x))
    (define (s3 x) (- (* 3 x) (* 4 (cube x))))
    (if (< (abs x) 0.01) x
        (s3 (sin (/ x 3.0)))
        )
    )


; возведение в степень

(define (even? x) (= 0 (remainder x 2)))

(define (exp x n)
    (cond
        ((= n 0) 1)
        ((even? n) (exp (* x x) (/ n 2)))
        (else (* x (exp x (- n 1))))
        )
    )

(define (exp-rec x n)
    (cond
        ((= n 0) 1)
        ((even? n) (exp (* x x) (/ n 2)))
        (else (* x (exp x (- n 1))))
        )
    )    

(define (exp x n)
    (define (iter x n a)
        (cond
            ((= n 0) a)
            ((even? n) (iter (* x x) (/ n 2) a))
            (else (iter x (- n 1) (* a x))) 
            )
        )
    (iter x n 1)
    )


; умножение по примеру exp

(define (mult1 a b)
    (if (= b 0) 0
        (+ a (mult1 a (- b 1)))
        )
    )

(define (mult2 a b)
    (define (iter b res)
        (if (= b 0) res
            (iter (- b 1) (+ res a)))
            )
    (iter b 0)
    )

(define (mult3 a b)
    (define (double x) (+ x x))
    (define (halve x) (/ x 2))

    (cond 
        ((= b 0) 0)
        ((even? b) (mult3 (double a) (halve b)))
        (else (+ a (mult3 a (- b 1))))
        )
    )

(display "hello\n")
(display (sin 1234))
(display "\n")