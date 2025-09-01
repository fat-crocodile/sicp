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

; segment

(define (make-time-segment t f) 
    (let ((q (make-queue)))
        (insert! q f)
        (cons t q)
    )
)
(define (get-time s) (car s))
(define (add-proc s f) (insert! (cdr s) f))
(define (run-all-proc s) 
    (let ((q (cdr s)))
        (define (iter)
            (if (empty-queue? q) #f
                (begin
                    ((front q))
                    (delete! q)
                    (iter)
                )
            )
        )
        (iter)
    )
)

; agenda

(define (make-agenda) (list 0))

(define (current-time a) (car a))
(define (empty-agenda? a) (null? (cdr a)))


(define (run-first-event a)
    (let ((fe (cadr a)) (rest (cddr a)))
        (set-car! a (get-time fe))
        (set-cdr! a rest)
        (run-all-proc fe)
    )
)

(define (add-event a dt f)
    (let ((t (+ dt (current-time a))) (data (cdr a)))
        (define (iter events)
            (if (null? events) 
                (list (make-time-segment t f))
                (let ((fe (car events)))
                    (cond 
                        ((< t (get-time fe))  (cons (make-time-segment t f) events) )
                        ((= t (get-time fe))  (add-proc fe f)  events) 
                        (else (cons fe (iter (cdr events))))
                    )
                )
            )
        )
        (set-cdr! a (iter (cdr a)))
    )
)

(define the-agenda (make-agenda))
(define (after-delay d f)
    (add-event the-agenda d f)
)

(define (propagate)
    (if (empty-agenda? the-agenda) 'done
        (begin
            (run-first-event the-agenda)
            (propagate)
        )
    )
)

; wire

(define (make-wire)
    (let ((v 0) (proc '()))
        (define (set-signal! new)
            (if (= v new) #f
                (begin
                    (set! v new)
                    (map (lambda (f) (f)) proc)
                )
            )
        )
        (define (add-action! f)
            (set! proc (cons f proc))
            (f)
        )
        (define (me msg)
            (cond
                ((eq? msg 'get-signal) v)
                ((eq? msg 'set-signal!) set-signal!) 
                ((eq? msg 'add-action!) add-action!)
                (else (error #f "unknown wire command" msg))
            )
        )
        me
    )
)

(define (get-signal w) (w 'get-signal))
(define (set-signal! w v) ((w 'set-signal!) v))
(define (add-action! w f) ((w 'add-action!) f))

(define (probe wire name)
    (define (f)
        (display name)
        (display " ")
        (display (current-time the-agenda))
        (display " new value = ")
        (display (get-signal wire))
        (newline)
    )
    (add-action! wire f)
)

; base logic 
(define inverter-delay 2)
(define and-delay 3)
(define or-delay 5)

(define (logical-not x)
    (cond
        ((= x 0) 1)
        ((= x 1) 0)
        (else (error #f "logical-not: unknown signal value" x))
    )
)

(define (logical-and x y)
    (cond
        ((or (= x 0) (= y 0)) 0)
        ((and (= x 1) (= y 1)) 1)
        (else (error #f "logical-and: unknown signal value" x y))
    )
)

(define (logical-or x y)
    (cond
        ((or (= x 1) (= y 1)) 1)
        ((and (= x 0) (= y 0)) 1)
        (else (error #f "logical-or: unknown signal value" x y))
    )
)

(define (inverter a b)
    (define (inner)
        (let ((val (logical-not (get-signal a))))
            (after-delay inverter-delay (lambda () (set-signal! b val)))
        )
    )
    (add-action! a inner)
)

(define (and-gate a b c)
    (define (inner)
        (let ((val (logical-and (get-signal a) (get-signal b))))
            (after-delay and-delay (lambda () (set-signal! c val)))
        )
    )
    (add-action! a inner)
    (add-action! b inner)    
)

(define (or-gate a b c)
    (define (inner)
        (let ((val (logical-or (get-signal a) (get-signal b))))
            (after-delay or-delay (lambda () (set-signal! c val)))
        )
    )
    (add-action! a inner)
    (add-action! b inner)    
)

; adder

(define (half-adder a b s c)
    (define d (make-wire))
    (define e (make-wire))
    (and-gate a b c)
    (or-gate a b d)
    (inverter c e)
    (and-gate d e s)   
)

(define (full-adder a b c-in s c-out)
    (define d (make-wire))
    (define e (make-wire))
    (define f (make-wire))
    (half-adder b c-in d e)
    (half-adder a d s f)
    (or-gate f e c-out)
)

; test

(define i1 (make-wire))
(define i2 (make-wire))
(define sum (make-wire))
(define carry (make-wire))

(half-adder i1 i2 sum carry)

(probe sum "sum")
(probe carry "carry")