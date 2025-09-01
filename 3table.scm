(define (make-table same-key?)
    (let ((tbl (list "*table*")))
        (define (assoc t key)
            (cond 
                ((null? t) #f)
                ((same-key? (caar t) key) (car t))
                (else (assoc (cdr t) key))
            )
        )
        (define (lookup key)
            (let ((record (assoc (cdr tbl) key)))
                (if record (cdr record)
                    #f
                )
            )
        )
        (define (insert! key value)
            (let ((record (assoc (cdr tbl) key)))
                (if record 
                    (set-cdr! record value)
                    (set-cdr! tbl (cons (cons key value) (cdr tbl)))
                )
            )
        )
        (define (items t)
            (if (null? t) '()
                (cons (car t) (items (cdr t)))
            )
        )
        (define (dispatch msg)
            (cond
                ((eq? msg 'lookup) lookup)
                ((eq? msg 'insert!) insert!)
                ((eq? msg 'items) (lambda () (items (cdr tbl))))
                (else (error #f "unknown table message" msg))
            )
        )
        dispatch
    )
)

(define (memoize f)
    (let ((tbl (make-table equal?)))
        (lambda (x)
            (let ((saved ((tbl 'lookup) x)))
                (if saved saved
                    (let ((value (f x)))
                        ((tbl 'insert!) x value)
                        value
                    )
                )
            )
        )
    )
)

(define mem-fib
    (memoize
        (lambda (n)
            (cond 
                ((= n 0) 0)
                ((= n 1) 1)
                (else (+ (mem-fib (- n 1)) (mem-fib (- n 2))))
            )
        )
    )
)

(define (fib n)
    (cond 
        ((= n 0) 0)
        ((= n 1) 1)
        (else (+ (fib (- n 1)) (fib (- n 2))))
    )
)

(define fib (memoize fib))