(define (add a b)
    (make-interval 
        (+ (lower-bound a) (lower-bound b))
        (+ (upper-bound a) (upper-bound b))
    )
)

(define (mul a b)
    (let (
        (p1 (* (lower-bound a) (lower-bound b)))
        (p2 (* (lower-bound a) (upper-bound b)))
        (p3 (* (upper-bound a) (lower-bound b)))
        (p4 (* (upper-bound a) (upper-bound b)))                
    )
        (make-interval 
            (min p1 p2 p3 p4)   
            (max p1 p2 p3 p4)
        )
    )
)

(define (contains? a x)
    (and (< (lower-bound a) x) (> (upper-bound a) x))
)


(define (div a b)
    (if (contains? b 0) 
        (error "divizion by zero" b)
        (let ((l (/ 1 (lower-bound b))) (u (/ 1 (upper-bound b)))) 
            (mul a (make-interval (min l u) (max l u)))
        )
    )
)


(define (make-interval a b) (cons a b))
(define (make-interval2 a b) (cons (- a b) (+ a b)))
(define (make-interval3 a b) 
    (let ((w (abs (* a b 0.01))))
        (cons (- a w) (+ a w))
    )
)

(define (lower-bound a) (car a))
(define (upper-bound a) (cdr a))
(define (center a) (/ (+ (lower-bound a) (upper-bound a)) 2))
(define (width a) (/ (- (upper-bound a) (lower-bound a)) 2))
(define (width-percent a) (* (/ (width a) (center a)) 100))


(define (print1 a) 
    (display (format "~,2f - ~,2f" (lower-bound a) (upper-bound a)))
)

(define (print2 a)
    (display (format "~,2f +/- ~,2f" (center a) (width a)))
)

(define (print3 a)
    (display (format "~,2f +/- ~,2f%" (center a) (width-percent a)))
)

(define i1 (make-interval 10 12))
(define i2 (make-interval 25 18))

(define (par1 r1 r2)
    (div (mul r1 r2) (add r1 r2))
)

(define (par2 r1 r2)
    (let (
        (one (make-interval 1 1))
    )
        (div 
            one 
            (add (div one r1) (div one r2))
        )
    )
)