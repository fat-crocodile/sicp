(define (make-account balance)
    (define (withdraw v)
        (if (> v balance) 
            "not enought money"
            (begin
                (set! balance (- balance v))
                balance
            )
        )
    )
    (define (deposit v)
        (set! balance (+ balance v))
        balance
    )

    (define (dispatch name)
        (cond
            ((eq? name 'withdraw) withdraw)
            ((eq? name 'deposit) deposit)
            (else
                (error #f "Unknown request" name)
            )
        )
    )
    dispatch
)


(define (make-account balance password)
    (define (withdraw v)
        (if (> v balance) 
            "not enought money"
            (begin
                (set! balance (- balance v))
                balance
            )
        )
    )
    (define (deposit v)
        (set! balance (+ balance v))
        balance
    )

    (define (dispatch pwd name)
        (cond
            ((not (eq? password pwd)) (error #f "incorrect password"))
            ((eq? name 'withdraw) withdraw)
            ((eq? name 'deposit) deposit)
            (else
                (error #f "Unknown request" name)
            )
        )
    )
    dispatch
)

(define (make-joint acc oldpass newpass)
    (lambda (pass name)
        (if (eq? pass newpass)
            (acc oldpass name)
            (error #f "incorrect password")
        )
    )
)

(define f 
    (let ((prev 0) (first #t))
        (lambda (v)
            (if first
                (begin 
                    (set! first #f)
                    (set! prev v)
                    0
                )
                (let ((p prev))
                    (set! prev v)
                    p
                )
            )
        )
    )
)


(define (make-accumulator v)
    (lambda (v2)
        (set! v (+ v v2))
        v
    )
)

(define (make-monitored f)
    (let ((count 0))
        (lambda (v) 
            (if (eq? v 'how-many-calls?) count
                (begin
                    (set! count (+ count 1))
                    (f v)
                )
            )
        )
    )
)

(define (rand-update x)
    (define m 18446744073709551616) ; 4294967296)
    (define a 6364136223846793005) ; 1664525)
    (define c 1442695040888963407) ; 1013904223)
    (remainder (+ (* x a) c) m)
)

(define rand
    (let ((x 1234))
        (lambda (action)
            (cond
                ((eq? action 'reset) (set! x 1234))
                ((eq? action 'generate) 
                   (set! x (rand-update x))
                    x
                )
            )
        )
    )
)

(define (monte-carlo trials test)
    (define (iter remaining passed)
        (cond
            ((= 0 remaining) (/ passed trials))
            ((test) (iter (- remaining 1) (+ passed 1)))
            (else (iter (- remaining 1) passed))
        )
    )
    (iter trials 0)
)

(define (estimate-pi n)
    (define (test)
        (= 1 (gcd (rand) (rand)))
    )

    (sqrt (/ 6 (monte-carlo n test)))
)


(define (estimate-pi2 n)
    (define (test)
        (let ((a (random 1.0)) (b (random 1.0)))
            (> 1 (+ (* a a) (* b b)))
        )
    )

    (* 4.0 (monte-carlo n test))
)
