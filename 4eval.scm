(define apply-in-underlying-scheme apply)

(define (apply procedure arguments)
    (display "apply\n")
    (cond
        ((primitive-procedure? procedure) (apply-primitive-procedure procedure arguments))
        ((compound-procedure? procedure)
            (procedure-display procedure)
            (newline)
            (eval-sequence
                (procedure-body procedure)
                (extend-environment 
                    (procedure-parameters procedure)
                    arguments
                    (procedure-environment procedure)
                )
            )
        )
        (else (assertion-violation 'apply "unknown procedure type"))
    )
)


(define (eval exp env)
    (display "eval\n")
    (cond
        ((self-evaluating? exp) exp)
        ((variable? exp) (lookup-variable-value exp env))
        ((application? exp)
            (apply (eval (operator exp) env) (list-of-values (operands exp) env))
        )
        ((quoted? exp) (text-of-quotation exp))
        ((assignment? exp) (eval-assignment exp env))
        ((definition? exp) (eval-definition exp env))
        ((if? exp) (eval-if exp env))
        ((or? exp) (eval-or (or-expressions exp) env))
        ((and? exp) (eval-and (and-expressions exp) env))
        ((let? exp) (eval (let->combination exp) env))
        ((let*? exp) (eval (let*->combination exp) env))
        ((lambda? exp)
            (make-procedure (lambda-parameters exp) (lambda-body exp) env)
        )
        ((begin? exp) (eval-sequence (begin-actions exp) env))
        ((cond? exp) (eval (cond->if exp) env))
        (else
            (assertion-violation 'eval "unknown expression type" exp)
        )
    )
)


(define (list-of-values exps env)
    (if (no-operands? exps) '()
        (cons (eval (first-operand exps) env) 
            (list-of-values (rest-operands exps) env)
        )
    )
)

(define (eval-if exp env)
    (if (true? (eval (if-predicate exp) env)) 
        (eval (if-consequent exp) env)
        (eval (if-alternative exp) env)
    )
)


(define (eval-or exps env)
    (if  (null? exps) 'false
        (let ((v (eval (car exps) env)))
            (if (or (true? v) (null? (cdr exps))) v
                (eval-or (cdr exps) env)
            )
        )
    )
)

(define (eval-and exps env)
    (if  (null? exps) 'true
        (let ((v (eval (car exps) env)))
            (if (or (not (true? v)) (null? (cdr exps))) v
                (eval-and (cdr exps) env)
            )
        )
    )
)

(define (eval-sequence exps env)
    (if (last-exp? exps) (eval (first-exp exps) env)
        (begin
            (eval (first-exp exps) env)
            (eval-sequence (rest-exps exps) env)
        )
    )
)

(define (eval-assignment exp env)
    (set-variable-value! 
        (assignment-variable exp) 
        (eval (assignment-value exp) env) 
        env)
    'ok
)

(define (eval-definition exp env)
    (define-variable! 
        (definition-variable exp) 
        (eval (definition-value exp) env) 
        env)
    'ok
)

;;;;; exp type predicates 

(define (tagged-list? val tag)
    (and (pair? val) (eq? (car val) tag))
)

(define (self-evaluating? exp)
    (or (number? exp) (string? exp))
)

(define (variable? exp) (symbol? exp))

(define (quoted? exp) (tagged-list? exp 'quote))
(define (text-of-quotation exp) (cadr exp))

(define (assignment? exp) (tagged-list? exp 'set!))
(define (assignment-variable exp) (cadr exp))
(define (assignment-value exp) (caddr exp))

(define (definition? exp) (tagged-list? exp 'define))
(define (definition-variable exp) 
    (if (symbol? (cadr exp)) (cadr exp) (caadr exp))
)
(define (definition-value exp) 
    (if (symbol? (cadr exp)) (caddr exp) 
        (make-lambda (cdadr exp) (cddr exp))
    )
)
(define (make-definition name value)
    (list 'define name value)
)

(define (lambda? exp) (tagged-list? exp 'lambda))
(define (lambda-parameters exp) (cadr exp))
(define (lambda-body exp) (cddr exp))

(define (make-lambda parameters body)
    (cons 'lambda (cons parameters body))
)

(define (if? exp) (tagged-list? exp 'if))
(define (if-predicate exp) (cadr exp))
(define (if-consequent exp) (caddr exp))
(define (if-alternative exp) 
    (if (not (null? (cdddr exp))) (cadddr exp) 'false)
)

(define (make-if predicate consequent alternative)
    (list 'if predicate consequent alternative)
)


(define (or? exp) (tagged-list? exp 'or))
(define (or-expressions exp) (cdr exp))

(define (and? exp) (tagged-list? exp 'and))
(define (and-expressions exp) (cdr exp))


(define (begin? exp) (tagged-list? exp 'begin))
(define (begin-actions exp) (cdr exp))
(define (last-exp? exps) (null? (cdr exps)))
(define (first-exp exps) (car exps))
(define (rest-exps exps) (cdr exps))

(define (make-begin exps) (cons 'begin exps))

(define (sequence->exp seq)
    (cond
        ((null? seq) seq)
        ((last-exp? seq) (first-exp seq))
        (else (make-begin seq))
    )
)

(define (application? exp) (tagged-list? exp 'call))
(define (make-application proc params)
    (cons 'call (cons proc params))
)
(define (operator exp) (cadr exp))
(define (operands exp) (cddr exp))
(define (no-operands? ops) (null? ops))
(define (first-operand ops) (car ops))
(define (rest-operands ops) (cdr ops))


(define (cond? exp) (tagged-list? exp 'cond))
(define (cond-clauses exp) (cdr exp))

(define (cond-predicate clause) (car clause))
(define (cond-actions clause) (cdr clause))
(define (cond-else-clause? clause) (eq? (cond-predicate clause) 'else))

(define (cond->if exp)
    (expand-clauses (cond-clauses exp))
)

(define (expand-clauses clauses)
    (if (null? clauses) 'false
        (let ((first (car clauses)) (rest (cdr clauses)))
            (if (cond-else-clause? first)
                (if (null? rest) 
                    (sequence->exp (cond-actions first))
                    (assertion-violation 'cond-expand-clauses "else clause is not the last one")
                )
                (make-if
                    (cond-predicate first)
                    (sequence->exp (cond-actions first))
                    (expand-clauses rest)
                )
            )
        )
    )
)


(define (let? exp) (tagged-list? exp 'let))
(define (let-named? exp) (symbol? (cadr exp)))

(define (let-name exp) (cadr exp))
(define (let-parameters exp) 
    (if (let-named? exp) (caddr exp) (cadr exp))
)
(define (let-body exp) 
    (if (let-named? exp) (cdddr exp) (cddr exp))
)

(define (let->combination exp) 
    (let ((names (map car (let-parameters exp))) (values (map cadr (let-parameters exp))))
        (if (not (let-named? exp))
            (make-application (make-lambda names (let-body exp)) values)
            (make-begin
                (list
                    (make-definition (let-name exp) (make-lambda names (let-body exp)))
                    (make-application (let-name exp) values)
                )
            )
        )
    )
)

(define (make-let parameters body)
    (cons 'let (cons parameters body))
)

(define (let*? exp) (tagged-list? exp 'let*))
(define (let*-parameters exp) (cadr exp)) 
(define (let*-body exp) (cddr exp)) 

(define (let*->combination exp) 
    (let ((params (let*-parameters exp)))
        (if (null? params)
            (make-begin (let*-body exp))
            (make-let
                (list (car params))
                (list (let*->combination (make-let* (cdr params) (let*-body exp))))
            )
        )
    )
)

(define (make-let* parameters body)
    (cons 'let* (cons parameters body))
)

(define (true? exp) (not (eq? exp 'false)))
(define (false? exp) (eq? exp 'false))

(define (make-procedure parameters body env)
    (list 'procedure parameters body env)
)
(define (compound-procedure? exp) (tagged-list? exp 'procedure))
(define (procedure-parameters exp) (cadr exp))
(define (procedure-body exp) (caddr exp))
(define (procedure-environment exp) (cadddr exp))

(define (procedure-display exp) (caddr exp)
    (display (list (car exp) (cadr exp) (caddr exp) "<env>" (length exp)))
)


;;; environments

(define (enclosing-environment env) (cdr env))
(define (first-frame env) (car env))
(define the-empty-environment '())

(define (make-frame names values) (cons names values))
(define (frame-names frame) (car frame))
(define (frame-values frame) (cdr frame))

(define (add-binding-to-frame! name value frame)
    (set-car! frame (cons name (car frame)))
    (set-cdr! frame (cons value (cdr frame)))
)

(define (extend-environment names values env)
    (cons (make-frame names values) env)
)

(define (lookup-variable-value var env)
    (define (iter env)
        (define (scan names values)
            (cond
                ((null? names) (iter (enclosing-environment env)))
                ((eq? var (car names)) (car values))
                (else (scan (cdr names) (cdr values)))
            )
        )
        (if (equal? env the-empty-environment) 
            (assertion-violation 'lookup-variable-value "unknown variable" var)
            (let ((frame (first-frame env)))
                (scan (frame-names frame) (frame-values frame))
            )
        )
    )
    (iter env)
)

(define (set-variable-value! var val env)
    (define (iter env)
        (define (scan names values)
            (cond
                ((null? names) (iter (enclosing-environment env)))
                ((eq? var (car names)) (set-car! values val))
                (else (scan (cdr names) (cdr values)))
            )
        )
        (if (equal? env the-empty-environment) 
            (assertion-violation 'lookup-variable-value "unknown variable" var)
            (let ((frame (first-frame env)))
                (scan (frame-names frame) (frame-values frame))
            )
        )
    )
    (iter env)
)

(define (define-variable! var val env)
    (let ((frame (first-frame env)))
        (define (scan names values)
            (cond
                ((null? names) (add-binding-to-frame! var val frame))
                ((eq? var (car names)) (set-car! values val))
                (else (scan (cdr names) (cdr values)))
            )
        )
        (scan (frame-names frame) (frame-values frame))
    )
)

;;; primitive procs

(define (primitive-procedure? proc)
    (tagged-list? proc 'primitive)
)

(define (primitive-implementation proc) (cadr proc))

(define primitive-procedures
    (list
        (list '+ +)
        (list '* *)
        (list '- -)
        (list '/ /)
        (list '= (lambda (a b) (if (= a b) 'true 'false)))
        (list 'car car) 
        (list 'cdr cdr)
        (list 'cons cons)
        (list 'null? null?)                                      
    )
)

(define primitive-procedure-names (map car primitive-procedures))
(define primitive-procedure-objects 
    (map (lambda (p) (list 'primitive (cadr p))) primitive-procedures)
)

(define (apply-primitive-procedure proc args)
    (display proc)
    (display " ")
    (display args)
    (newline)
    (apply-in-underlying-scheme (primitive-implementation proc) args)
)

;; test

(define (setup-environment)
    (let ((env (extend-environment 
                    primitive-procedure-names
                    primitive-procedure-objects
                    the-empty-environment)))
        (define-variable! 'true #t env)
        (define-variable! 'false #f env)
        env
    )
)


(define global (setup-environment))

(define env (extend-environment '(a b c) '(1 2 3) global))

(eval '(define inc (lambda (x) (call + x 1))) env)

(eval '(define fact (lambda (x) (if (call = x 0) 1 (call * x (call fact (call - x 1)))))) env)


; (eval (list '+ 'a 'b) env)