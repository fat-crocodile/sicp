(define (id x) x)
(define (inc x) (+ x 1))


(define (accumulate combine start f a next b)
    (if (> a b) start
        (combine (f a) (accumulate combine start f (next a) next b))
    )
)

(define (filtered-accumulate combine start f a next b filter)
    (define (iter a res)
        (cond
            ((> a b) res)
            ((filter a) (iter (next a) (combine (f a) res)))
            (else (iter (next a) res)) 
        )
    )

    (iter a start)
)


;(define (sum f a next b)
;    (define (iter a res)
;        (if (> a b) res
;            (iter (next a) (+ res (f a)))
;        )
;    )
;    (iter a 0)
;)

(define (sum f a next b)
    (accumulate + 0 f a next b)
)

(define (product f a next b)
    (accumulate * 1 f a next b)
)


;(define (product f a next b)
;    (define (iter a res)
;        (if (> a b) res 
;            (iter (next a) (* res (f a)))
;        )
;    )
;    (iter a 1)
;)

(define (sum-int a b)
    (sum 
        (lambda (x) x) 
        a 
        (lambda (x) (+ 1 x)) 
        b)
)

(define (sum-cube a b)
    (sum (lambda (x) (* x x x)) a (lambda (x) (+ 1 x)) b)
)

(define (pi/8 n)
    (* 8
        (sum 
            (lambda (x) (/ 1.0 (* x (+ x 2)))) 
            1 
            (lambda (x) (+ 4 x)) 
            n
        )
    )
)

(define (cube x) (* x x x))

(define (integral f a b dx)
    (sum 
        (lambda (x) (* dx (f x))) 
        (+ a (/ dx 2))
        (lambda (x) (+ x dx))
        b 
    )
)

(define (even? n) (= 0 (remainder n 2)))

(define pi 3.141592653589793238462643)

(define (integral2 f a b n)
    (define h (/ (- b a) n))
    (define (ff k) 
        (cond
            ((= k 0) (f a))
            ((= k n) (f b))
            ((even? k) (* 2 (f (+ a (* h k)))))
            (else (* 4 (f (+ a (* h k)))))
        )
    )
    (* (/ h 3)
        (sum 
            ff 
            0
            (lambda (x) (+ x 1))
            n 
        )
    )
)



(define (factorial n) 
    (product (lambda (x) x) 1 (lambda (x) (+ 1 x)) n)
)

(define (pi/4 n)
    (* 4
        (product 
            (lambda (x) (/ (* (- x 1) (+ x 1)) (* x x))) 
            3.0 
            (lambda (x) (+ 2 x)) 
            n
        )
    )
)