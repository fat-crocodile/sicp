(define (count-pairs-1 d)
    (if 
        (not (pair? d)) 0
        (+ 1 (count-pairs-1 (car d)) (count-pairs-1 (cdr d)))
    )
)

(define (empty)
    '()
)

(define (belong? x set)
    (if (null? set) 
        #f 
        (if (eq? x (car set)) 
            #t 
            (belong? x (cdr set))
        )
    )
)

(define (adjoin x set)
    (if (belong? x set) set (cons x set))
)

(define (union s1 s2)
    (if (null? s1) s2 
        (adjoin (car s1) (union (cdr s1) s2))
    )
)

(define (unique-pairs d) 
    (define (iter d res)
        (cond
            ((not (pair? d)) res)
            ((and (belong? (car d) res) (belong? (cdr d) res)) (adjoin d res))
            ((belong? (car d) res) (iter (cdr d) (adjoin d res)))
            ((belong? (cdr d) res) (iter (car d) (adjoin d res)))
            (else
                (iter (car d) (iter (cdr d) (adjoin d res)))
            )
        )
    )

    (iter d (empty))
)

(define (count-pairs-2 d)
    (length (unique-pairs d))
)

(define (last-pair x)
    (if (null? (cdr x)) x
        (last-pair (cdr x))
    )
)

(define (make-loop x)
    (set-cdr! (last-pair x) x)
    x
)

(define (has-loop? x)
    (define (iter x seen)
        (cond
            ((null? x) #f)
            ((belong? x seen) #t)
            (else (iter (cdr x) (cons x seen)))
        )
    )
    (iter x (empty))
)

(define (has-loop2? x)
    (define (iter a b)
        (cond
            ((null? b) #f)
            ((null? (cdr b)) #f)
            ((eq? a b) #t)
            (else (iter (cdr a) (cddr b)))
        )
    )

    (if (null? x) #f
        (iter x (cdr x))
    )
)

; queue

(define (make-queue)
    (cons '() '())
)

(define (empty-queue? q) (null? (car q)))

(define (front q) (caar q))

(define (insert! q x)
    (if (empty-queue? q)
        (begin
            (set-car! q (cons x '()))
            (set-cdr! q (car q))
            q
        )
        (begin
            (set-cdr! (cdr q) (cons x '()))
            (set-cdr! q (cddr q))
            q
        )
    )
)

(define (delete! q)
    (let ((x (caar q)))
        (set-car! q (cdar q))
        q
    )
)

; queue-2

(define (make-queue2)
    (let ((front-ptr '()) (rear-ptr '()))
        (define (empty?)
            (null? front-ptr)
        )
        (define (front)
            (car front-ptr)
        )
        (define (insert! x)
            (if (empty?)
                (begin
                    (set! front-ptr (cons x '()))
                    (set! rear-ptr front-ptr)
                )
                (begin
                    (set-cdr! rear-ptr (cons x '()))
                    (set! rear-ptr (cdr rear-ptr))
                )
            )
        )
        (define (delete!)
            (set! front-ptr (cdr front-ptr))
        )
        (define (to-list)
            front-ptr
        )
        (define (dispatch m)
            (cond
                ((eq? m 'empty) (empty))
                ((eq? m 'front) (front))
                ((eq? m 'insert) insert!)
                ((eq? m 'delete) (delete!))
                ((eq? m 'to-list) (to-list))
            )
        )
        dispatch
    )
)

; deque

(define (make-item v . x)
    (if (null? x) 
        (list v '() '())
        (cons v x)
    )
)

(define (item-value i) (car i))
(define (item-next i) (cadr i))
(define (item-prev i) (caddr i))

(define (item-set-next! i n)
    (set-car! (cdr i) n)
)

(define (item-set-prev! i p)
    (set-car! (cddr i) p)
)

(define (make-deque)
    (cons '() '())
)

(define (empty-deque? q) (null? (car q)))

(define (front-value q) (item-value (car q)))
(define (rear-value q) (item-value (cdr q)))

(define (insert-front! q x)
    (if (empty-deque? q)
        (begin
            (set-car! q (make-item x))
            (set-cdr! q (car q))
            q
        )
        (let ((i (make-item x (car q) '())))
            (item-set-prev! (car q) i) 
            (set-car! q i)
            q
        )
    )
)


(define (insert-rear! q x)
    (if (empty-deque? q)
        (begin
            (set-car! q (make-item x))
            (set-cdr! q (car q))
            q
        )
        (let ((i (make-item x '() (cdr q))))
            (item-set-next! (cdr q) i) 
            (set-cdr! q i)
            q
        )
    )
)

(define (delete-front! q)
    (set-car! q (item-next (car q)))
    (if (not (null? (car q)))
        (item-set-prev! (car q) '())
        '()
    )
    q
)

(define (delete-rear! q)
    (set-cdr! q (item-prev (cdr q)))
    (if (not (null? (cdr q)))
        (item-set-next! (cdr q) '())
        '()
    )
    q
)

(define (deque-to-list q)
    (define (iter i)
        (if (null? i) '()
            (cons (item-value i) (iter (item-next i)))
        )
    )
    (iter (car q))
)