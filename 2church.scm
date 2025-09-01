; Church numbers

(define zero (lambda (f) (lambda (x) x)))

(define one (lambda (f) (lambda (x) (f x))))

(define two (lambda (f) (lambda (x) (f (f x)))))




(define (add-1 n) 
    (lambda (f) 
        (lambda (x) 
            (f ((n f) x))
        )
    )
)


(define three (add-1 two))

(define four (add-1 three))

(define five (add-1 four))



(define (add n m) 
    (lambda (f) 
        (lambda (x) 
            ((m f) ((n f) x))
        )
    )
)

(define (mul n m) 
    (lambda (f) 
        (lambda (x) 
            ((m (n f)) x)
        )
    )
)


(define (inc-i x) (+ x 1))

(define (inc-s x) (string-append x "|"))

(define (inc-l x) (cons 1 x))
