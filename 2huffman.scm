(define symbol car)
(define weight cadr)
(define (make-symbol s w) (list s w))

(define (insert-ordered predicate? x lst)
    (cond
        ((null? lst) (list x))
        ((predicate? x (car lst)) (cons x lst))
        (else 
            (cons (car lst) (insert-ordered predicate? x (cdr lst)))
        )
    )
)


(define (make-code symbols)
    (cond
        ((null? symbols) '())
        ((null? (cdr symbols)) (symbol (car symbols)))
        (else
            (let ((a (car symbols)) (b (cadr symbols)) (rest (cddr symbols)))
                (let ((ab (make-symbol (list (symbol a) (symbol b))  (+ (weight a) (weight b)))))
                    (make-code
                        (insert-ordered
                            (lambda (x y) (< (weight x) (weight y)))
                            ab
                            rest
                        )
                    )
                )
            )
        )
    )
)

(define (tree->table tree)
    (define (append-tables t1 t2)
        (define (f prefix smb) (cons (car smb)  (cons prefix (cdr smb))))
        (append
            (map (lambda (smb) (f 0 smb)) t1)
            (map (lambda (smb) (f 1 smb)) t2)            
        )
    )

    (cond
        ((null? tree) '())  
        ((not (pair? tree)) (list (cons tree '())))
        (else
            (append-tables
                (tree->table (car tree))
                (tree->table (cadr tree))                
            )
        )
    )
)

(define (find-code table smb)
    (cond 
        ((null? table) (error #f "symbol is not found" smb))
        ((eq? (caar table) smb) (cdar table))
        (else 
            (find-code (cdr table) smb)
        )
    )
)

(define (encode text table)
    (if (null? text) '()
        (append 
            (find-code table (car text))
            (encode (cdr text) table)
        )
    )
)

(define (decode code tree)
    (define (iter code branch)
        (cond
            ((not (pair? branch)) 
                (cons branch (iter code tree))
            ) 
            ((null? code) '())
            (else
                (iter 
                    (cdr code) 
                    ((if (= 0 (car code)) car cadr) branch)    
                ) 
            )
        )
    )
    (iter code tree)
)