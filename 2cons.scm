(define (add-rat a b)
    (make-rat 
        (+ (* (numer a) (denom b)) (* (numer b) (denom a)))
        (* (denom a) (denom b)) 
    )
)

(define (mult-rat a b)
    (make-rat 
        (* (numer a) (numer b))
        (* (denom a) (denom b)) 
    )
)

(define (div-rat a b)
    (make-rat 
        (* (numer a) (denom b))
        (* (denom a) (numer b)) 
    )
)

(define (sub-rat a b)
    (make-rat 
        (- (* (numer a) (denom b)) (* (numer b) (denom a)))
        (* (denom a) (denom b)) 
    )
)

(define (print-rat a)
    (display (numer a))
    (display "/")
    (display (denom a))
)

(define (equ-rat? a b)
    (=  
        (* (numer a) (denom b))
        (* (denom a) (numer b)) 
    )
)

(define (gcd a b)
    (if (= 0 b) a (gcd b (remainder a b)))
)


(define (make-rat n d)
    (let ((g (gcd (abs n) (abs d))))
        (let ((a (/ n g)) (b (/ d g))) 
            (if (< 0 b)
                (cons a b)
                (cons (- a) (- b))
            )
        )
    )
)
(define numer car)
(define denom cdr)

; points

(define (make-point x y) (cons x y))
(define get-x car)
(define get-y cdr)

(define (print-point p)
    (display "(")
    (display (get-x p))
    (display ", ")
    (display (get-y p))
    (display ")")
)

; segments

(define (make-segment p1 p2) (cons p1 p2))
(define start-segment car)
(define end-segment cdr)

(define (midpoint-segment s)
    (let ((p1 (start-segment s)) (p2 (end-segment s)))
        (make-point
            (/ (+ (get-x p1) (get-x p2)) 2)
            (/ (+ (get-y p1) (get-y p2)) 2)            
        )
    )
)

; rectangles

(define (make-rect p1 p2)
    (let (
            (x1 (get-x p1))
            (x2 (get-x p2))
            (y1 (get-y p1))
            (y2 (get-y p2))
        )

        (cons
            (make-point (min x1 x2) (min y1 y2))
            (make-point (max x1 x2) (max y1 y2))            
        )
    )
)

(define left-bottom car)
(define right-upper cdr)

(define (rect-horiz r)
    (-
        (get-x (right-upper r))
        (get-x (left-bottom r))        
    )
)

(define (rect-vert r)
    (-
        (get-y (right-upper r))
        (get-y (left-bottom r))        
    )
)

(define (area r)
    (* (rect-horiz r) (rect-vert r))
)

(define (perimeter r)
    (* 2 (+ (rect-horiz r) (rect-vert r)))
)

; cool cons

(define (mycons1 a b)
    (define (dispatch m)
        (cond
            ((= m 0) a)
            ((= m 1) b)
            (else (error "argument not 0 or 1" m))            
        )
    )
    dispatch
)

(define (mycar1 p) (p 0))
(define (mycdr1 p) (p 1))


(define (mycons2 a b)
    (lambda (f) (f a b))
)

(define (mycar2 p)
    (p (lambda (a b) a))
)

(define (mycdr2 p)
    (p (lambda (a b) b))
)

; integer cons

(define (even? n) (= 0 (remainder n 2)))

(define (pow a n)
    (cond 
        ((= 0 n) 1)
        ((even? n) (pow (* a a) (/ n 2)))
        (else (* a (pow a (- n 1))))
    )
)

(define (mycons3 a b)
    (* (pow 2 a) (pow 3 b))
)

(define (mycar3 p)
    (if (even? p) 
        (+ 1 (mycar3 (/ p 2))) 
        0
    )
)

(define (mycdr3 p)
    (if (= 0 (remainder p 3)) 
        (+ 1 (mycdr3 (/ p 3))) 
        0
    )
)


