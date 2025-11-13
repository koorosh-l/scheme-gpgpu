(define-module (utils)
  #:use-module (rnrs bytevectors)
  #:export (lnr))

(define-syntax lnr
  (syntax-rules ()
    [(_ exp ...)
     (let ([e (begin exp ...)])
       (format (current-output-port)
               "-----~a @ ~a--->~a\n"
               (current-filename)
               (cdar (current-source-location))
               e))]))

(define-public (dump bv)
  (map (lambda (i)
         (format #f "0x~x" i))
       (bytevector->uint-list bv 'little 4)))
(define-public (sub old new x)
  (cond
   [(null? x) '()]
   [(pair? (car x)) (cons (sub old new (car x)) (sub old new (cdr x)))]
   [(equal? old (car x)) (cons new (sub old new (cdr x)))]
   [else (cons (car x) (sub old new (cdr x)))]))

(define-public (tree-map func x)
  (cond
   [(null? x) x]
   [(pair? (car x)) (cons (tree-map func (car x))
                          (tree-map func (cdr x)))]
   [else (cons (func (car x)) (tree-map func (cdr x)))]))
(define-public (subp pred? new x)
  (tree-map (lambda (i) (if (pred? i) new i)) x))
