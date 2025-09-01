(define-syntax lazy
    (syntax-rules ()
        ((_ v)
            (let ((ready #f) (value #f))
                (lambda ()
                    (if ready value
                        (let ((res v))
                            (set! ready #t)
                            (set! value res)
                            res
                        )
                    )
                )
            )
        )
    )
)


(define-syntax stream-cons
    (syntax-rules ()
        ((_ a b)
            (cons a (lazy b))
        )
    )
)


(define ones (stream-cons 1 ones))

(define (stream-car s)
    (car s)
)
(define (stream-cdr s)
    (force (cdr s))
)

(define (stream-ref s n)
    (if (= n 0) (stream-car s)
        (stream-ref (stream-cdr s) (- n 1))
    )
)

(define (stream-map f . args)
    (define (iter args)
        (if (null? (car args)) '()
            (stream-cons 
                (apply f (map stream-car args))
                (iter (map stream-cdr args))
            )
        )
    )
    (iter args)
)

(define (stream-for-each f s)
    (if (null? s) 'done
        (begin
            (f (stream-car s))
            (stream-for-each f (stream-cdr s))
        )
    )
)

(define (display-stream s)
    (stream-for-each (lambda (x) (display x) (newline)) s)
)

(define (stream-filter pred s)
    (if (null? s) '()
        (let ((a (stream-car s)))
            (if (pred a) (stream-cons a (stream-filter pred (stream-cdr s)))
                (stream-filter pred (stream-cdr s))
            )
        )
    )
)

(define (stream-enum-interval a b)
    (define (iter n)
        (if (= n b) '()
            (stream-cons n (iter (+ n 1)))
        )
    )
    (iter a)
)

(define (divides? a n)
    (= 0 (remainder n a))
)

(define (prime? n)
    
    (define (iter i)
        (cond 
            ((> (* i i) n) #t)
            ((divides? i n) #f)
            (else (iter (+ i 2)))
        )
    )

    (cond
        ((< n 2) #f)
        ((= n 2) #t)
        ((even? n) #f)
        (else (iter 3))
    )
)

(define (show x)
    (display "show: ")
    (display x)
    (newline)
    x
)

(define (stream-take n s)
    (define (iter i s)
        (cond 
            ((= i n) '())
            ((null? s) '())
            (else (cons (stream-car s) (iter (+ i 1) (stream-cdr s))))
        )
    )
    (iter 0 s)
)

(define (integers-starting-from n)
    (stream-cons n (integers-starting-from (+ n 1)))
)

(define (fibgen a b)
    (stream-cons a (fibgen b (+ a b)))
)

(define (sieve stream)
    (let ((a (stream-car stream)))
        (stream-cons
            a
            (sieve (stream-filter (lambda (x) (not (divides? a x))) (stream-cdr stream)))
        )
    )
)

(define primes (sieve (integers-starting-from 2)))

(define (add-stream s1 s2)
    (stream-map + s1 s2)
)

(define (scale-stream v s)
    (stream-map (lambda (x) (* x v)) s)
)

(define (mul-stream s1 s2)
    (stream-map * s1 s2)
)

(define integers (stream-cons 1 (add-stream integers ones)))

(define fibs (stream-cons 0 (stream-cons 1 (add-stream fibs (stream-cdr fibs)))))

(define double (stream-cons 1 (scale-stream 2 double)))

(define primes2 (stream-cons 2 (stream-filter primes2? (integers-starting-from 3))))

(define (primes2? n)
    (define (iter s)
        (let ((p (stream-car s)))
            (cond 
            ((> (* p p) n) #t)
            ((divides? p n) #f)
            (else (iter (stream-cdr s)))
            )
        )
    )
    (iter primes2)
)

(define factorials (stream-cons 1 (mul-stream factorials (integers-starting-from 2))))

(define (partial-sums s)
    (define (iter v s)
        (if (null? s) '()
            (let ((a (+ v (stream-car s))))        
                (stream-cons a (iter a (stream-cdr s)))
            )
        )
    )
    (iter 0 s)
)

(define (merge2 s1 s2)
    (cond
        ((null? s1) s2)
        ((null? s2) s1)
        (else
            (let ((a (stream-car s1)) (b (stream-car s2)))
                (if (< a b)
                    (stream-cons a (merge2 (stream-cdr s1) s2))
                    (stream-cons b (merge2 s1 (stream-cdr s2)))                
                )
            )
        )    
    )
)

(define (merge s1 . s)
    (define (iter s1 s)
        (if (null? s) s1
            (iter (merge2 s1 (car s)) (cdr s))
        )
    )
    (iter s1 s)
)

(define (unique s)
    (define (iter prev s)
        (if (null? s) '()
            (let ((a (stream-car s)))
                (if (equal? prev a) 
                    (iter a (stream-cdr s)) 
                    (stream-cons a (iter a (stream-cdr s))) 
                )
            )
        )    
    )
    (iter 'none s)
)

(define Hamming (stream-cons 1 (unique (merge (scale-stream 2 Hamming) (scale-stream 3 Hamming) (scale-stream 5 Hamming)))))


(define (expand nom den radix)
    (stream-cons
        (quotient nom den)
        (let ((rem (remainder nom den)))
            (if (= rem 0) '()
                (expand (* rem radix) den radix)
            )
        )
    )
)

;; series


(define (integrate-series s)
    (define (iter i s)
        (stream-cons
            (/ (stream-car s) i)
            (iter (+ i 1) (stream-cdr s))
        )
    )
    (iter 1 s)
)

(define (eval-series s x)
    (define (iter s xx prev)
        (let ((val  (+ prev (* (stream-car s) xx))  ))
            (stream-cons
                val   
                (iter (stream-cdr s) (* xx x) val)
            )
        )
    )
    (iter s 1 0)
)

(define exp-series (stream-cons 1 (integrate-series exp-series)))

(define sine-series (stream-cons 0 (integrate-series cosine-series)))

(define cosine-series (stream-cons 1 (stream-map (lambda (x) (- x)) (integrate-series sine-series))))

(define add-series add-stream)

(define (mul-series s1 s2)
    (stream-cons
        (* (stream-car s1) (stream-car s2))
        (add-series
            (mul-series s1 (stream-cdr s2))
            (scale-stream (stream-car s2) (stream-cdr s1))            
        )
    )
)

(define (negate-series s) (stream-map (lambda (x) (- x)) s))

(define (invert-unit-series s)
    (stream-cons
        1
        (negate-series (mul-series (invert-unit-series s) (stream-cdr s)))
    )
)

(define (div-series s1 s2)
    (let ((a (stream-car s2)))
        (if (= a 0) (assertion-violation 'div-series "zero division")
            (let ((b (/ 1 a)))
                (mul-series
                    (scale-stream b s1)
                    (invert-unit-series (scale-stream b s2))
                )
            )
        )
    )
)

;;;;;;;;; 

(define (sqrt-improve guess x)
    (/ (+ guess (/ x guess)) 2)
)

(define (sqrt-stream x)
    (define guesses (stream-cons 1.0 (stream-map (lambda (g) (sqrt-improve g x)) guesses)))
    guesses
)

(define last-n 0)

(define (pi-components n)
    (when (> n last-n) 
        (set! last-n n)
    )
    (stream-cons (/ 1 n) (scale-stream -1 (pi-components (+ n 2))))
)

(define pi-stream (scale-stream 4.0 (partial-sums (pi-components 1))))

(define (square x) (* x x))


(define (euler-transform s)
    (let (
        (s0 (stream-ref s 0))
        (s1 (stream-ref s 1))
        (s2 (stream-ref s 2))                
    )
        (stream-cons
            (- s2 (/ (square (- s2 s1)) (+ s0 (* -2 s1) s2)))
            (euler-transform (stream-cdr s))
        )
    )
)

(define (make-tableau transform s)
    (stream-cons
        (stream-car s)
        (make-tableau transform (transform s))
    )
)

(define (stream-limit stream tolerance)
    (define (iter prev s)
        (let ((s0 (stream-car s)))
            (if (< (abs (- s0 prev)) tolerance) s0
                (iter s0 (stream-cdr s))
            )
        )
    )
    (iter (stream-car stream) (stream-cdr stream))
)

(define (log2-components n)
    (stream-cons (/ 1 n) (negate-series (log2-components (+ n 1))))
)

(define log2-stream (stream-map inexact (partial-sums (log2-components 1))))


;;; pairs streams

(define (interleave weight a b)
    (cond 
        ((null? a) b)
        ((null? b) a)
        (else
            (let ((a0 (stream-car a)) (b0 (stream-car b)))
                (if (< (weight b0) (weight a0))
                    (stream-cons b0 (interleave weight a (stream-cdr b)))
                    (stream-cons a0 (interleave weight (stream-cdr a) b))                
                )
            
            )
        )        
    )
)

(define (stream-head n S)
    (define (iter i s)
        (if (>= i n) '()
            (stream-cons
                (stream-car s)
                (iter (+ i 1) (stream-cdr s))
            )
        )
    )
    (iter 0 S)
)

(define (stream-append s1 s2)
    (if (null? s1) s2
        (stream-cons (stream-car s1) (stream-append (stream-cdr s1) s2))
    )
)

(define (pairs S T)
    (define (iter n t)
        (let ((s0 (stream-car S)) (t0 (stream-car t))) 
            (stream-cons
                (list s0 t0)
                (stream-append
                    (stream-map 
                        (lambda (x) (list x t0))
                        (stream-head n (stream-cdr S))
                    )
                    (iter (+ n 1) (stream-cdr t))
                )
            )
        )
    )
    (iter 0 T)
)


(define (triples S T U)
    (define (iter n u)
        (let ((s0 (stream-car S)) (t0 (stream-car T)) (u0 (stream-car u))) 
            (stream-cons
                (list s0 t0 u0)
                (stream-append
                    (stream-map 
                        (lambda (x) (list (car x) (cadr x) u0))
                        (stream-cdr (stream-head (/ (* n (+ n 1)) 2) (pairs S T)))
                    )
                    (iter (+ n 1) (stream-cdr u))
                )
            )
        )
    )
    (iter 1 U)
)

(define (pythagorean? x)
    (let ((a (car x)) (b (cadr x)) (c (caddr x)))
        (= (square c) (+ (square a) (square b)))
    )
)

;(define (pairs S T)
;    (define (iter i n s t)
;        (let ((s0 (stream-car s)) (t0 (stream-car t))) 
;            (stream-cons
;                (list s0 t0)
;                (if (= i n) 
;                    (iter 0 (+ n 1) S (stream-cdr t))
;                    (iter (+ i 1) n (stream-cdr s) t)
;                )
;            )
;        )
;    )
;    (iter 0 0 S T)
;)

(define (weighted-pairs weight S T)
    (let ((s0 (stream-car S)) (t0 (stream-car T))) 
        (stream-cons
            (list s0 t0)
            (interleave weight
                (stream-map (lambda (x) (list s0 x)) (stream-cdr T))
                (weighted-pairs weight (stream-cdr S) (stream-cdr T))
            )
        )
    )
)

(define (w-sum p) (apply + p))
(define (w-square p) (apply + (map square p)))
(define (w-cube p) (apply + (map (lambda (x) (* x x x)) p)))

(define (ramajan)
    (define s (weighted-pairs w-cube integers integers))

    (define (iter prev prev-pairs s)
        (let* ((s0 (stream-car s)) (w (w-cube s0)))
            (cond 
                ((= prev w)  (iter w  (cons s0 prev-pairs) (stream-cdr s)))
                ((> 2 (length prev-pairs)) (iter w (list s0) (stream-cdr s)))
                (else 
                    (stream-cons
                        (list prev prev-pairs)
                        (iter w (list s0) (stream-cdr s))
                    )
                )               
            )
        )
    )
    (iter 0 '() s)
)

(define (ramajan-squares)
    (define s (weighted-pairs w-square integers integers))

    (define (iter prev prev-pairs s)
        (let* ((s0 (stream-car s)) (w (w-square s0)))
            (cond 
                ((= prev w)  (iter w  (cons s0 prev-pairs) (stream-cdr s)))
                ((> 3 (length prev-pairs)) (iter w (list s0) (stream-cdr s)))
                (else 
                    (stream-cons
                        (list prev prev-pairs)
                        (iter w (list s0) (stream-cdr s))
                    )
                )               
            )
        )
    )
    (iter 0 '() s)
)

