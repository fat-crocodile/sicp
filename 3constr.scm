;;; connectors

(define (for-each-except ex f values)
    (cond 
        ((null? values) '())
        ((eq? ex (car values)) (for-each-except ex f (cdr values)))
        (else 
            (f (car values))
            (for-each-except ex f (cdr values))
        )
    )
)

(define (make-connector)
    (let ((x '()) (informant #f) (constraints '()))
        (define (set-my-value! v auth)
            (cond 
                ((not (has-value? me)) 
                    (set! x v) 
                    (set! informant auth)
                    (for-each-except auth inform-about-value constraints)
                )
                ((not (= x v))
                    (error #f "Contradiction" x v)
                )
            ) 
        )
        (define (forget-my-value! auth)
            (if (eq? informant auth) 
                (begin
                    (set! informant #f)
                    (for-each-except auth inform-about-no-value constraints)
                )
            )
        )
        (define (connect constr)
            (set! constraints (cons constr constraints))
        )
        (define (me msg)
            (cond
                ((eq? msg 'has-value?) (if informant #t #f))
                ((eq? msg 'value) x)                
                ((eq? msg 'set-value!) set-my-value!)
                ((eq? msg 'forget-value!) forget-my-value!)                
                ((eq? msg 'connect) connect)                
            )
        )
        me
    )
)

(define (has-value? conn) (conn 'has-value?))
(define (get-value conn) (conn 'value))

(define (set-value! conn v auth)
    ((conn 'set-value!) v auth)
)

(define (forget-value! conn auth)
    ((conn 'forget-value!) auth)
)

(define (connect conn constr)
    ((conn 'connect) constr)
)

;;; constraints

(define (inform-about-value constr) (constr 'I-have-a-value))
(define (inform-about-no-value constr) (constr 'I-lost-my-value))

(define (constant value conn)
    (define (me request) 
        (error #f "unknown request CONSTANT" request)
    )
    (connect conn me)
    (set-value! conn value me)
    me
)

(define (probe name conn) 
    (define (process)
        (display "Probe: ")
        (display name)
        (display " = ")
        (display (if (has-value? conn) (get-value conn) "?"))
        (newline)
    )
    (define (me request)
         (cond
            ((eq? request 'I-have-a-value) (process))
            ((eq? request 'I-lost-my-value) (process))
            (else (error #f "unknown request PROBE" request))
        )
    )
    (connect conn me)
    me
)

(define (adder a1 a2 sum)
    (define (process-new-value)
        (cond
            ((and (has-value? a1) (has-value? a2)) (set-value! sum (+ (get-value a1) (get-value a2)) me))
            ((and (has-value? a1) (has-value? sum)) (set-value! a2 (- (get-value sum) (get-value a1)) me))
            ((and (has-value? a2) (has-value? sum)) (set-value! a1 (- (get-value sum) (get-value a2)) me))            
        )
    )
    (define (process-forget-value)
        (forget-value! a1 me)
        (forget-value! a2 me)
        (forget-value! sum me)
        (process-new-value)
    )
    (define (me request)
        (cond
            ((eq? request 'I-have-a-value) (process-new-value))
            ((eq? request 'I-lost-my-value) (process-forget-value))
            (else (error #f "unknown request ADDER" request))
        )
    )

    (connect a1 me)
    (connect a2 me)
    (connect sum me)
    me
)


(define (multiplier m1 m2 prod)
    (define (process-new-value)
        (cond
            ((and (has-value? m1) (= (get-value m1) 0)) (set-value! prod 0 me))
            ((and (has-value? m2) (= (get-value m2) 0)) (set-value! prod 0 me))

            ((and (has-value? m1) (has-value? m2)) (set-value! prod (* (get-value m1) (get-value m2)) me))
            ((and (has-value? prod) (has-value? m1)) (set-value! m2 (/ (get-value prod) (get-value m1)) me))
            ((and (has-value? prod) (has-value? m2)) (set-value! m1 (/ (get-value prod) (get-value m2)) me))                        
        )
    )
    (define (process-forget-value)
        (forget-value! m1 me)
        (forget-value! m2 me)
        (forget-value! prod me)
        (process-new-value)
    )
    (define (me request)
        (cond
            ((eq? request 'I-have-a-value) (process-new-value))
            ((eq? request 'I-lost-my-value) (process-forget-value))
            (else (error #f "unknown request MULTIPLIER" request))
        )
    )

    (connect m1 me)
    (connect m2 me)
    (connect prod me)
    me
)

;;; cx

(define (cv v)
    (let ((x (make-connector)))
        (constant v x)
        x
    )
)

(define (c+ a b)
    (let ((x (make-connector)))
        (adder a b x)
        x
    )
)

(define (c* a b)
    (let ((x (make-connector)))
        (multiplier a b x)
        x
    )
)

(define (c/ a b)
    (let ((x (make-connector)))
        (multiplier x b a)
        x
    )
)

;;; test

(define C (make-connector))
(define F (make-connector))

(define (celsius-farenhate c)
    (c+ (c/ (c* c (cv 9)) (cv 5)) (cv 32)) 
)

(define F (celsius-farenhate C))
