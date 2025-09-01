(define (fixed-point f guess err count)
    (let ((next (f guess)))
        (display guess)
        (newline)
        (cond 
            ((= count 0) 
                (display "count = 0\n")
                0)
            ((> err (abs (- next guess))) next)
            (else (fixed-point f next err (- count 1)))
        )
    )
)

(define (phy err)
    (fixed-point
        (lambda (x) (+ 1 (/ 1.0 x)))
        1.0
        err
        100
    )
)

(define (cont-fract n d count)
    (define (iter i res)
        (if (< i 0) 
            res
            (iter (- i 1) (/ (n i) (+ (d i) res))) 
        )
    )

    (iter count 0)
)


(define (cont-fract-r n d count)
    (define (iter i)
        (if (> i count) 
            0
            (/ (n i) (+ (d i) (iter (+ i 1)))) 
        )
    )

    (iter 0)
)

(define (one i) 1.0)

(define (euler-d i) 
    (if (not (= (remainder i 3) 1)) 1
        (* 2 (+ 1 (div i 3)))
    )
)

(define (mytan x count)
    (define (n i)
        (if (= i 0) x (- (* x x)))
    )
    (define (d i) (+ 1 (* 2 i)))

    (cont-fract n d count)
)

(define (deriv f)
    (let ((dx 0.000001))
        (lambda (x) (/ (- (f (+ x dx)) (f x))  dx))
    )
)

(define (newton-transform f)
    (lambda (x) 
        (- 
            x 
            (/ (f x) ((deriv f) x))
        )
    )
)

(define (newton f guess)
    (fixed-point (newton-transform f) guess 0.000001 100)
)

(define (exp x n)
    (if (= n 0) 1
        (* x (exp x (- n 1)))
    )
)


(define (mysqrt x n)
    (newton (lambda (y) (- (exp y n) x))  1.0)
)

(define (cubic a b c)
    (lambda (x) (+ (* x x x) (* a x x) (* b x) c))
)

(define (average-dump f)
    (lambda (x) (/  (+ x (f x)) 2.0))
)


(define (repeated f n)
    (define (iter x c)
        (if (= c n) 
            x
            (iter (f x) (+ c 1))
        )
    )
    (lambda (x) (iter x 0))
)

(define (mysqrt2 a n)
    (fixed-point
        ((repeated average-dump 3) (lambda (x) (/ a (exp x (- n 1))) ))
        1.0
        0.00001
        100
    )
)


(define (iterative-improve good? improve)
    (define (iter x)
        (if (good? x)
            x
            (iter (improve x))
        )
    )
    iter
)

(define (close-enougth? a b err)
    (> err (abs (- a b)))
)


(define (mysqrt3 x)
    ((iterative-improve
        (lambda (y) (close-enougth? x (* y y) 0.00001))
        (lambda (y) (/ (+ y (/ x y)) 2.0))
    ) 1)
)


(define (fixed-point2 f guess)
    ((iterative-improve
        (lambda (y) (close-enougth? y (f y) 0.00001))
        f
    ) guess)
)
