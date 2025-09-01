(define (print field n)
    (define (print-row i q)
        (cond 
            ((> i n) (newline))
            (else (display (if (= i q) "Q " ". "))  (print-row (+ i 1) q))
        )
    )

    (cond 
        ((null? field) (newline))
        (else 
            (print-row 1 (car field))
            (print (cdr field) n)
        )
    ) 
)

(define (check field)
    (define (on-fire? row col)
        (or (= (car field) col) (= (abs (- row 1)) (abs (- (car field) col))))
    )

    (define (iter row field) 
        (if (null? field) #t
            (if (on-fire? row (car field)) #f
                (iter (+ 1 row) (cdr field))
            )
        )
    )

    (iter 2 (cdr field))
)

(define (solve n)
    (define (iter i)
        (if (= i 1)
            (map list (enum-int 1 n))
            (filter 
                check
                (flatmap
                    (lambda (field)
                        (map  (lambda (col) (cons col field))  (enum-int 1 n))
                    )
                    (iter (- i 1))
                )
            )
        )
    )
    (iter n)
)