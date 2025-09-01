; three versions of set implementation

; unordered list

(define (belong? x set)
    (cond 
        ((null? set) #f)
        ((= x (car set)) #t)
        (else (belong? x (cdr set)))
    )
)

(define (adjoin x set)
    (if (belong? x set) set
        (cons x set)
    )
)

(define (intersect set1 set2)
    (cond
        ((or (null? set1) (null? set2))  '())
        ((belong? (car set1) set2)  
            (cons
                (car set1)
                (intersect (cdr set1) set2)
            ) 
        ) 
        (else (intersect (cdr set1) set2))
    )
)

(define (union set1 set2)
    (cond
        ((null? set1) set2)
        ((null? set2) set1)
        ((belong? (car set1) set2)  
            (union (cdr set1) set2)
        ) 
        (else 
            (cons 
                (car set1)
                (union (cdr set1) set2)
            )
        )
    )
)

; ordered list

(define (belong-ol? x set)
    (cond 
        ((null? set) #f)
        ((= x (car set)) #t)
        ((< x (car set)) #f)
        (else (belong-ol? x (cdr set)))
    )
)

(define (adjoin-ol x set)
    (cond 
        ((null? set) (list x))
        ((= x (car set)) set)
        ((< x (car set)) (cons x set))
        (else 
            (cons 
                (car set)
                (adjoin-ol x (cdr set))
            )
        )
    )
)

(define (intersect-ol set1 set2)
    (cond
        ((or (null? set1) (null? set2))  '())
        ((= (car set1) (car set2)) 
            (cons
                (car set1)
                (intersect-ol (cdr set1) (cdr set2)) 
            )
        )
        ((> (car set1) (car set2)) 
            (intersect-ol set1 (cdr set2)) 
        )
        (else (intersect-ol (cdr set1) set2))
    )
)

(define (union-ol set1 set2)
    (cond
        ((null? set1) set2)
        ((null? set2) set1)
        ((< (car set1) (car set2)) 
            (cons
                (car set1)
                (union-ol (cdr set1) set2) 
            )
        )
        ((> (car set1) (car set2)) 
            (cons
                (car set2)
                (union-ol set1 (cdr set2)) 
            )
        )
        (else 
            (cons
                (car set1)
                (union-ol (cdr set1) (cdr set2)) 
            )
        )
    )
)

; tree set

(define (make-tree x l r) (list x l r))

(define (tree-root tree) 
    (car tree)
)

(define (tree-left tree) 
    (cadr tree)
)

(define (tree-right tree) 
    (caddr tree)
)

(define (tree->list tree)
    (if (null? tree) '()
        (append 
            (tree->list (tree-left tree))
            (append
                (list (tree-root tree))
                (tree->list (tree-right tree))
            )
        )
    )
)


(define (list->tree lst)
    (car (partial-tree lst (length lst)))
)


(define (partial-tree lst n)
    (if (= n 0) 
        (cons '() lst)
        (let ((left-size (quotient (- n 1) 2)))
            (let ((left-partial (partial-tree lst left-size)))
                (let ((left (car left-partial)) (rest (cdr left-partial)) (right-size (- n 1 left-size)))
                    (let ((root (car rest)) (right-part (partial-tree (cdr rest) right-size)))
                        (cons
                            (make-tree
                                root
                                left
                                (car right-part)
                            )
                            (cdr right-part)
                        )
                    )
                )
            )            
        )
    )
)


(define (belong-tr? x tree)
    (if (null? tree) #f
        (let ((root (tree-root tree)))        
            (cond
                ((= x root) #t)
                ((< x root) (belong-tr? x (tree-left tree)))
                (else (belong-tr? x (tree-right tree)))            
            )
        )
    )
)


(define (adjoin-tr x tree)
    (if (null? tree) (make-tree x '() '())
        (let ((root (tree-root tree)))        
            (cond
                ((= x root) tree)
                ((< x root) 
                    (make-tree
                        root
                        (adjoin-tr x (tree-left tree))
                        (tree-right tree)
                    )
                )
                (else 
                    (make-tree
                        root
                        (tree-left tree)
                        (adjoin-tr x (tree-right tree))
                    )
                )     
            )
        )
    )
)


(define (intersect-tr tr1 tr2)
    (let ((ls1 (tree->list tr1)) (ls2 (tree->list tr2)))
        (list->tree
            (intersect-ol ls1 ls2)
        )
    )
)

(define (union-tr tr1 tr2)
    (let ((ls1 (tree->list tr1)) (ls2 (tree->list tr2)))
        (list->tree
            (union-ol ls1 ls2)
        )
    )
)


; test

(define (test bel adj int un make-list n)
    (define (random-set k res)
        (if (= k 0) res 
            (random-set (- k 1) (adj (random (* 2 n)) res))
        )
    )
    (random-seed 42)
    (let ((start (real-time)))
        (let ((a (random-set n '())) (b (random-set n '())))
            (let ((step (real-time)))
                (let ((c (int a b)) (d (un a b)))
                    (display (- (real-time) step))
                    (newline)
                    (display (- step start))
                    (list 
                        (make-list c)
                        (make-list d)
                    )
                )
            )
        )
    )
)