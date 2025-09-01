(define (empty-poly? p) (null? p))
(define (first-term p) (car p))
(define (rest-terms p) (cdr p))
(define (order t) (car t))
(define (coeff t) (cadr t))
(define (make-term o c) (list o c))

(define (add-terms p1 p2)
    (cond 
        ((empty-poly? p1) p2)
        ((empty-poly? p2) p1)
        (else
            (let ((t1 (first-term p1)) (t2 (first-term p2)))
                (cond 
                    ((> (order t1) (order t2)) (cons t1 (add-terms (rest-terms p1) p2)))
                    ((< (order t1) (order t2)) (cons t2 (add-terms p1 (rest-terms p2))))
                    (else
                        (let ((c (+ (coeff t1) (coeff t2)))  (tail (add-terms (rest-terms p1) (rest-terms p2))))
                            (if (= 0 c) tail
                                (cons (make-term (order t1) c) tail)
                            )
                        )
                    )                    
                )
            )
        )
    )
)

(define (for-each-term f p)
    (map f p)
)


(define (neg-terms p)
    (for-each-term
        (lambda (t) (make-term (order t) (- (coeff t))))
        p
    )
)

(define (sub-terms p1 p2) (add-terms p1 (neg-terms p2)))

(define (mult-shift p o c)
    (for-each-term
        (lambda (t) (make-term (+ (order t) o) (* (coeff t) c)))
        p
    )
)

(define (div-terms p1 p2)
    (define (sub-divider p o c)
        (sub-terms p (mult-shift (rest-terms p2) o c))
    )

    (if (empty-poly? p1) (cons '() '())
        (let ((t1 (first-term p1)) (t2 (first-term p2)))
            (if (< (order t1) (order t2)) (cons '() p1)
                (let ((o (- (order t1) (order t2))) (c (/ (coeff t1) (coeff t2))))
                    (let ((res (div-terms (sub-divider (rest-terms p1) o c) p2)))
                        (cons
                            (cons (make-term o c) (car res))
                            (cdr res)
                        )
                    )
                )
            )
        )
    )
)


(define (mul-terms p1 p2)
    (if (empty-poly? p2) '()
        (let ((t (first-term p2)))
            (add-terms
                (mult-shift p1 (order t) (coeff t))
                (mul-terms p1 (rest-terms p2))
            )
        )
    )
)

(define (remainder-terms p1 p2)
    (cdr (div-terms p1 p2))
)

(define (pseudo-remainder-terms p1 p2)
    (let ((t1 (first-term p1)) (t2 (first-term p2)))
        (let ((o1 (order t1)) (o2 (order t2)))
            (if (< o1 o2) p1 
                (cdr (div-terms (mult-shift p1 0 (expt (coeff t2) (+ 1 (- o1 o2)))) p2))
            )
        )
    )
)

(define (all-coeff-gcd p)
    (let ((coeffs (map coeff p)))
        (fold-left gcd (car coeffs) (cdr coeffs))
    )
)


(define (gcd-terms a b)
    (if (empty-poly? b) 
        (let ((g (all-coeff-gcd a)))
            (for-each-term
                (lambda (t) (make-term (order t) (/ (coeff t) g))) 
                a)
        )
        (gcd-terms b (pseudo-remainder-terms a b))
    )
)

(define p1 '((2 1) (1 -2) (0 1)))
(define p2 '((2 11) (0 7)))
(define p3 '((2 13) (0 5)))
(define q1 (mul-terms p1 p2))
(define q2 (mul-terms p1 p3))
