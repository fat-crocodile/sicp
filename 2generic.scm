
(define (attach-tag tag value) (cons tag value))

(define (type-tag t)
    (cond
        ((integer? t) 'integer)
        ((real? t) 'real)
        (else (car t))
    )
)

(define (value t)
    (cond
        ((integer? t) t)
        ((real? t) t)
        (else (cdr t))
    )
)

(define op-table (make-table equal?))



(define (put op type f)
    ((op-table 'insert!) (list op type) f)
)

(define (get op type)
    (let ((res ((op-table 'lookup) (list op type))))
        res
        ;(if res res
        ;    (error #f "unknown function" op type)
        ;)
    )
)

;; useful procs

(define (square x) (* x x))

(define (sign x)
    (cond 
        ((< x 0) -1)
        ((> x 0) 1)
        (else 0)
    )
)

(define (near? x y)
    (let ((dist (abs (- x y))))
        (> 1e-10 dist)
    )
)

(define (real-remainder x y)
    (define (iter x y)
        (cond
            ((< x y) x)
            ((< x (* y 2)) (- x y))            
            (else 
                (iter (iter x (* y 2)) y)
            )
        )
    )

    (let ((y (abs y)))
        (cond
            ((= y 0) (error #f "divizion by zero")) 
            ((< x 0) (- y (iter (- x) y)))
            (else 
                (iter x y)
            )
        )
    )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; different complex realizations
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (install-rectangular-package)
    (define (make-from-real-imag x y) (cons x y))
    (define (real-part z) (car z))
    (define (imag-part z) (cdr z))

    (define (magnitude z)
        (sqrt (+ (square (real-part z)) (square (imag-part z))))
    )
    (define (angle z) (atan (imag-part z) (real-part z)))
    (define (make-from-mag-ang r a)
        (cons (* (cos ang) r) (* (sin ang) r))
    )

    (define (=zero? z)
        (and (near? 0 (real-part z)) (near? 0 (imag-part z)))
    )

    ;; 
    (define (tag x) (attach-tag 'rectangular x))

    (put 'real-part '(rectangular) real-part)
    (put 'imag-part '(rectangular) imag-part)
    (put 'magnitude '(rectangular) magnitude)
    (put 'angle '(rectangular) angle)
    (put '=zero? '(rectangular) =zero?)

    (put 'make-from-real-imag 'rectangular (lambda (x y) (tag (make-from-real-imag x y))))
    (put 'make-from-mag-ang 'rectangular (lambda (x y) (tag (make-from-mag-ang x y))))
    'done    
)

(define (install-polar-package)
    (define (make-from-mag-ang r a) (cons r a))
    (define (magnitude z) (car z))
    (define (angle z) (cdr z))

    (define (real-part z) (* (cos (angle z)) (magnitude z)))
    (define (imag-part z) (* (sin (angle z)) (magnitude z)))
    (define (make-from-real-imag x y)
        (cons 
            (sqrt (+ (square x) (square y))) 
            (atan y x)
        )
    )

    (define (=zero? z)
        (near? 0 (magnitude z))
    )

    (define (tag x) (attach-tag 'polar x))

    (put 'real-part '(polar) real-part)
    (put 'imag-part '(polar) imag-part)
    (put 'magnitude '(polar) magnitude)
    (put 'angle '(polar) angle)
    (put '=zero? '(polar) =zero?)

    (put 'make-from-real-imag 'polar (lambda (x y) (tag (make-from-real-imag x y))))
    (put 'make-from-mag-ang 'polar (lambda (x y) (tag (make-from-mag-ang x y))))
    'done    
)

; generic complex operations
(define (real-part z) (apply-generic 'real-part z))
(define (imag-part z) (apply-generic 'imag-part z))
(define (magnitude z) (apply-generic 'magnitude z))
(define (angle z) (apply-generic 'angle z))

(define (complex-zero? z) (apply-generic '=zero? z))

(define (complex-equ? z1 z2)
    (and 
        (near? (real-part z1) (real-part z2)) 
        (near? (imag-part z1) (imag-part z2)) 
    )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; complex package
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (install-complex-package)
    (define (make-from-real-imag x y)
        ((get 'make-from-real-imag 'rectangular) x y)
    )

    (define (make-from-mag-ang r a)
        ((get 'make-from-mag-ang 'polar) r a)
    )

    (define (add z1  z2)
        (make-from-real-imag 
            (+ (real-part z1) (real-part z2))
            (+ (imag-part z1) (imag-part z2))                    
        )
    )

    (define (sub z1  z2)
        (make-from-real-imag 
            (- (real-part z1) (real-part z2))
            (- (imag-part z1) (imag-part z2))
        )
    )

    (define (mul z1  z2)
        (make-from-mag-ang
            (* (magnitude z1) (magnitude z2))
            (+ (angle z1) (angle z2))            
        )
    )

    (define (div z1  z2)
        (make-from-mag-ang
            (/ (magnitude z1) (magnitude z2))
            (- (angle z1) (angle z2))            
        )
    )

    (define (tag x) (attach-tag 'complex x))

    (put 'real-part '(complex) real-part)
    (put 'imag-part '(complex) imag-part)
    (put 'magnitude '(complex) magnitude)
    (put 'angle '(complex) angle)
    (put '=zero? '(complex) complex-zero?)
    (put 'equ? '(complex complex) complex-equ?)

    (put 'raise '(complex) (lambda (a) a))
    (put 'can-drop? '(complex) (lambda (a) (= 0 (imag-part a))))
    (put 'drop '(complex) 
        (lambda (a) (if (= 0 (imag-part a)) (real-part a) (error #f "can not drop")))
    )

    (put 'add '(complex complex) (lambda (x y) (tag (add x y))))
    (put 'sub '(complex complex) (lambda (x y) (tag (sub x y))))
    (put 'mul '(complex complex) (lambda (x y) (tag (mul x y))))
    (put 'div '(complex complex) (lambda (x y) (tag (div x y))))

    (put 'make-from-real-imag 'complex (lambda (x y) (tag (make-from-real-imag x y))))
    (put 'make-from-mag-ang 'complex (lambda (x y) (tag (make-from-mag-ang x y))))
)

(define (make-complex-real-imag x y)
    ((get 'make-from-real-imag 'complex) x y)
)

(define (make-complex-mag-ang r a)
    ((get 'make-from-mag-ang 'complex) r a)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; rational package
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (install-rational-package)

    (define (numer r) (car r))
    (define (denom r) (cdr r))
    (define (make-rat a b)
        (let ((g (gcd a b)))
            (let ((n (/ a g)) (d (/ b g)))
                (cons
                    (* (abs n) (sign (* a b)))
                    (abs d)
                )
            )
        )
    )

    (define (add a b)
        (make-rat 
                (+ 
                    (* (numer a) (denom b))
                    (* (numer b) (denom a)))
                (* (denom a) (denom b))
        )
    )
    (define (sub a b)
        (make-rat 
                (- 
                    (* (numer a) (denom b))
                    (* (numer b) (denom a)))
                (* (denom a) (denom b))
        )
    )

    (define (mul a b)
        (make-rat (* (numer a) (numer b)) (* (denom a) (denom b)))
    )

    (define (div a b)
        (make-rat (* (numer a) (denom b)) (* (denom a) (numer b)))
    )

    (define (equ? a b)
        (=  (* (numer a) (denom b)) (* (numer b) (denom a)))
    )

    (define (=zero? a)
        (=  0 (numer a))
    )

    ;;
    (define (tag x) (attach-tag 'rational x))

    (put 'add '(rational rational) (lambda (x y) (tag (add x y))))
    (put 'sub '(rational rational) (lambda (x y) (tag (sub x y))))
    (put 'mul '(rational rational) (lambda (x y) (tag (mul x y))))
    (put 'div '(rational rational) (lambda (x y) (tag (div x y))))

    (put '=zero? '(rational) =zero?)
    (put 'equ? '(rational rational) equ?)    

    (put 'raise '(rational) (lambda (a) (attach-tag 'real (/ (numer a) (denom a)))))
    (put 'can-drop? '(rational) (lambda (a) (= 1 (denom a))))
    (put 'drop '(rational) 
        (lambda (a) 
            (if (= 1 (denom a)) (numer a) (error #f "can not drop"))
        )
    )

    (put 'make 'rational (lambda (n d) (tag (make-rat n d))))
)

(define (make-rational n d) 
    ((get 'make 'rational) n d)
)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; simple package
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (install-simple-package)
    (put 'add '(integer integer) (lambda (x y) (+ x y)))
    (put 'sub '(integer integer) (lambda (x y) (- x y)))
    (put 'mul '(integer integer) (lambda (x y) (* x y)))
    (put 'div '(integer integer) (lambda (x y) (/ x y)))

    (put '=zero? '(integer) (lambda (x) (= x 0)))
    (put 'equ? '(integer integer) (lambda (x y) (= x y)))    

    (put 'raise '(integer) (lambda (a) (make-rational a 1)))
    (put 'can-drop? '(integer) (lambda (a) #f))
    (put 'drop '(integer) (lambda (a) (error #f "can not drop")))

    (put 'add '(real real) (lambda (x y) (+ x y)))
    (put 'sub '(real real) (lambda (x y) (- x y)))
    (put 'mul '(real real) (lambda (x y) (* x y)))
    (put 'div '(real real) (lambda (x y) (/ x y)))

    (put '=zero? '(real) (lambda (x) (near? x 0)))
    (put 'equ? '(real real) (lambda (x y) (near? x y)))    

    (put 'raise '(real) (lambda (a) (make-complex-real-imag a 0)))
    (put 'can-drop? '(real) (lambda (a) #f))
    (put 'drop '(real) (lambda (a) (error #f "can not drop")))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; generic procedures
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (type-order t)
    (cond
        ((eq? t 'integer) 1)
        ((eq? t 'rational) 2)
        ((eq? t 'real) 3)
        ((eq? t 'complex) 4)
        (else (error #f "unknown type" t))        
    )
)

(define (less-abstract a b)
    ;(display (list "less-abstract" a b))
    ;(newline)
    (let ((t1 (type-tag a)) (t2 (type-tag b)))
        (< (type-order t1) (type-order t2))
    )
)

(define (drop-it a)
    (if (can-drop? a) (drop-it (drop a)) a)
)

(define (apply-generic-1 op arg)
    (define (iter arg)
        (let ((t (type-tag arg)) (v (value arg)))
            (let ((proc (get op (list t))))
                (cond
                    (proc (proc v))
                    ((can-raise? arg) (iter (rraise arg)))
                    (else (error #f "no method for these types" (list op t)))
                )
            )
        )    
    )

    (iter arg)
)

(define (apply-generic-2 op arg1 arg2)
    (define (iter arg1 arg2)
        (let ((t1 (type-tag arg1)) (t2 (type-tag arg2)))
            (let ((proc (get op (list t1 t2))))
                (cond
                    (proc (drop-it (proc (value arg1) (value arg2))))
                    ((less-abstract arg1 arg2) (iter (rraise arg1) arg2))
                    ((less-abstract arg2 arg1) (iter arg1 (rraise arg2)))                    
                    (else (error #f "no method for these types" (list op t1 t2)))
                )
            )
        )    
    )

    (iter arg1 arg2)
)


(define (apply-generic op . args)
    ;(display (list "apply-generic" op args))
    ;(newline)
    (cond 
        ((null? (cdr args)) (apply-generic-1 op (car args)))
        ((null? (cddr args)) (apply-generic-2 op (car args) (cadr args)))
        (else 
            (let ((type-tags (map type-tag args)))
                (let ((proc (get op type-tags)))
                    (if proc (apply proc (map value args))
                        (error #f "no method for these types" (list op type-tags))
                    )
                )
            )
        )
    )
)


(define (add a b) (apply-generic 'add a b))
(define (sub a b) (apply-generic 'sub a b))
(define (mul a b) (apply-generic 'mul a b))
(define (div a b) (apply-generic 'div a b))

(define (equ? a b) (apply-generic 'equ? a b))
(define (=zero? a) (apply-generic '=zero? a))

(define (real-part a) (apply-generic 'real-part a))
(define (imag-part a) (apply-generic 'imag-part a))
(define (angle a) (apply-generic 'angle a))
(define (magnitude a) (apply-generic 'magnitude a))



(define (can-raise? a) (not (eq? 'complex (type-tag a))))
(define (rraise a) 
    ;(display "rraise\n")
    (let ((t (type-tag a)) (v (value a)))
        (let ((proc (get 'raise (list t))))
            (proc v)
        )
    )
)
(define (can-drop? a) (apply-generic 'can-drop? a))
(define (drop a) (apply-generic 'drop a))




(define (sum a . b)
    (define (iter res b)
        (if (null? b) res
            (iter (add res (car b)) (cdr b))
        )
    )

    (iter a b)
)


(install-rectangular-package)
(install-polar-package)
(install-complex-package)
(install-simple-package)
(install-rational-package)