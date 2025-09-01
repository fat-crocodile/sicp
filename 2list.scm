(define (length x)
    (if (null? x) 0 (+ 1 (length (cdr x))))
)

(define (append a b)
    (if (null? a) b 
        (cons (car a) (append (cdr a) b))
    )
)


(define (last-pair x)
    (cond
        ((null? x) x)
        ((null? (cdr x)) x)
        (else (last-pair (cdr x)))
    )
)

(define (reverse x)
    (define (iter x res)
        (if (null? x) res
            (iter (cdr x)  (cons (car x) res))
        )
    )
    (iter x '())
)


(define (count-change value money)
    (cond 
        ((= 0 value) 1)
        ((null? money) 0)
        ((> 0 value) 0)
        (else
            (+ 
                (count-change (- value (car money)) money)
                (count-change value (cdr money))
            )
        )
    )
)

(define (sum . x)
    (define (iter x)
        (if (null? x) 0
            (+ (car x) (iter (cdr x)))
        )
    )
    (iter x)
)

(define (same-parity  x . y)
    (define (iter y)
        (if (null? y) '()
            (let ((a (car y)))
                (if (= (remainder a 2) (remainder x 2))
                    (cons a (iter (cdr y)))
                    (iter (cdr y))
                )
            )
        )
    )
    (iter (cons x y))
)

; trees

(define (deep-reverse x)
    (define (iter x res) 
        (cond 
            ((null? x) res)
            ((not (pair? (car x))) 
                (iter (cdr x) (cons (car x) res))
            )
            (else 
                (iter (cdr x) (cons (deep-reverse (car x)) res))
            )
        )
    )
    (iter x '())
)

(define (fringe tree)
    (define (iter x res) 
        (cond 
            ((null? x) res)
            ((pair? (car x)) 
                (iter (cdr x) (append (iter (car x) '()) res))
            )
            (else (iter (cdr x) (cons (car x) res)))
        )
    )

    (reverse (iter tree '()))
)

; binary-mobile 

(define (make-mobile left right)
    (list left right))

(define (make-branch length struct)
    (list length struct))

(define (left-branch mobile)
    (car mobile))

(define (right-branch mobile)
    (cadr mobile))

(define (brunch-length br)
    (car br))

(define (brunch-struct br)
    (cadr br))

(define (total-weight mobile)
    (if (not (pair? mobile)) mobile
        (+ 
            (total-weight (branch-struct (left-branch mobile)))
            (total-weight (branch-struct (right-branch mobile)))
        )
    )
)

(define (balanced? mobile)
    (define (torque br)
        (* (branch-lenght br) (total-weight (branch-struct br)))
    )

    (if (not (pair? mobile)) 
        #t
        (let ((left (left-branch mobile)) (right (right-branch mobile)))
            (and
                (balanced? (branch-struct left))
                (balanced? (branch-struct right))                 
                (= (torque left) (torque right))
            )
        )
    )
)

; trees again

(define (scale-tree factor tree)
    (cond
        ((null? tree) tree)
        ((not (pair? tree)) (* factor tree))
        (else
            (cons
                (scale-tree factor (car tree))
                (scale-tree factor (cdr tree))                
            )
        )
    )
)

(define (square-tree tree)
    (map 
        (lambda (subtree)
            (if (not (pair? subtree)) (* subtree subtree)
                (square-tree subtree)
            )
        )
        tree
    )
)

(define (map-tree f tree)
    (map
        (lambda (subtree)
            (if (not (pair? subtree))
                (f subtree)
                (map-tree f subtree)
            )
        )
        tree
    )
)

(define (subsets x)
    (if (null? x) 
        '(())
        (let ((y (subsets (cdr x))))
            (append
                y
                (map (lambda (s) (cons (car x) s)) y)
            )
        )
    )
)

(define (filter predicate seq)
    (cond 
        ((null? seq)  '())
        ((predicate (car seq)) (cons (car seq)  (filter predicate (cdr seq))))
        (else (filter predicate (cdr seq)))
    )
)

(define (accumulate op initial seq)
    (if (null? seq) 
        initial
        (op (car seq) (accumulate op initial (cdr seq)))
    )
)

(define (even? x) (= (remainder x 2) 0))
(define (odd? x) (not (even? x)))

(define (sum-odd-squares tree)
    (accumulate + 0
        (map 
            (lambda (x) (* x x))
            (filter odd? (fringe tree))    
        )
    )
)

(define (mymap f seq)
    (accumulate
        (lambda (x y) (cons (f x) y))
        '()
        seq
    )
)

(define (mylength seq)
    (accumulate
        (lambda (x y) (+ 1 y))
        0
        seq
    )
)

(define (myappend seq1 seq2)
    (accumulate
        cons
        seq2
        seq1
    )
)

; 

(define (horner x coeffs)
    (accumulate 
        (lambda (a res) (+ a (* res x)))
        0
        coeffs    
    )
)

(define (count-leaves tree)
    (accumulate
        +
        0
        (map (lambda (x) (if (pair? x) (count-leaves x) 1)) tree)
    )
)

(define (count-leaves2 tree)
    (accumulate
        (lambda (x y) (+ (if (pair? x) (count-leaves2 x) 1) y))
        0
        tree
    )
)

; 


(define (accumulate-n op initial seqs)
    (define (iter ss)
        (if (null? (car ss))  
            '()
            (cons
                (accumulate op initial (map car ss))
                (iter (map cdr ss))
            )
        )
    )    
    (iter seqs) 
)

; matrix & vector

(define (dot-product v w)
    (accumulate + 0 (map * v w))
)

(define (matrix-*-vector m v) 
    (map (lambda (w) (dot-product w v)) m)
)

(define (transpose m)
    (accumulate-n cons '() m)
)

(define (matrix-*-matrix m1 m2) 
    (map (lambda (v) (matrix-*-vector m1 v)) (transpose m2))
)

; fold

(define fold-right accumulate)

(define (fold-left op initial seq)
    (define (iter s res)
        (if (null? s) 
            res
            (iter (cdr s) (op res (car s)))
        )
    )
    (iter seq initial)
) 

(define (reverse-r seq)
    (fold-right (lambda (x y) (append y (list x))) '() seq)
)

(define (reverse-l seq)
    (fold-left (lambda (x y) (cons y x)) '() seq)
)

; nested maps

(define (enum-int a b)
    (define (iter x res)
        (if (< x a) res
            (iter (- x 1) (cons x res))
        )
    ) 
    (iter b '())
)

(define (flatmap f seq)
    (accumulate append '() (map f seq))
)

(define (unique-pairs n)
    (flatmap 
        (lambda (j) 
            (map 
                (lambda (i) (list j i)) 
                (enum-int (+ j 1) n)
            )
        )  
        (enum-int 1 n)
    )
)

(define (remove x seq)
    (filter (lambda (y) (not (= x y))) seq)
)

(define (permutations seq)
    (if  (null? seq) 
        '(())
        (flatmap 
            (lambda (x) 
                (map 
                    (lambda (subset) (cons x subset))
                    (permutations (remove x seq))
                )
            )
            seq
        )
    )
)

(define (unique-triples n)
    (flatmap
        (lambda (ij)
            (map
                (lambda (k) (append ij (list k)))
                (enum-int (+ (cadr ij) 1) n)
            )
        )
        (unique-pairs n)
    )
)

(define (ord-triples-sum n k)
    (filter
        (lambda (ijk) (= k (accumulate + 0 ijk)))
        (unique-triples n)
    )
)