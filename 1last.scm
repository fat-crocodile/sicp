(define (inc x) (+ x 1))

(define (square x) (* x x))

(define (cube x) (* x x x))

(define (double f) 
    (lambda (x) (f (f x)))
)

(define (compose f g)
    (lambda (x) (f (g x)))
)

(define (repeated f n)
    (lambda (x)
        (if (= 0 n) 
            x 
            (f ((repeated f (- n 1)) x))
        )
    )
)

(define (repeated2 f n)
    (if (= n 0)
        (lambda (x) x)
        (compose f (repeated f (- n 1)))
    )
)

(define (repeated3 f n)
    (define (iter x c)
        (if (= c n) 
            x
            (iter (f x) (+ c 1))
        )
    )
    (lambda (x) (iter x 0))
)


(define (smooth f dx)
    (lambda (x) 
        (/ 
            (+ 
                (f (- x dx))
                (f x) 
                (f (+ x dx))
            ) 
            3.0
        )
    )
)