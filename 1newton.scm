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
    (fixed-point (newton-transform f) guess )
)


(define (root f deriv x err)
    (if (< (abs (f x)) err) 
        x
        (root f deriv (- x (/ (f x) (deriv x))) err)
    ) 
)

(define (sqrt a) 
    (define err 0.00001)
    (define (improve x) (/ (+ x (/ a x)) 2))
    (define (fit? x) (> err (abs (- a (* x x)))))
    (define (iter x) 
        (if (fit? x) x (iter (improve x)))
        )
    (iter 1.0)
    )
