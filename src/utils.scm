(define-module (utils)
  #:use-module (rnrs bytevectors)
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:export (lnr receive mml))

(define-syntax lnr
  (syntax-rules ()
    [(_ exp ...)
     (let ([e (begin exp ...)])
       (format (current-output-port)
               "-----~a @ ~a--->~a\n~a\n<<<<<<\n"
               (current-filename)
               (current-source-location)
               `(exp ...)
               (call-with-output-string
                 (lambda (p) (pretty-print e p))))
       e)]))
(define-syntax-rule (receive vars vals . body)
  (call-with-values (lambda () vals)
    (lambda vars . body)))
(define-syntax-rule (mml e* ...) (lambda a (match a e* ...)))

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

(define-public (acc-map proc l)
  (define (inner l res acc)
    (cond
     [(null? l) (values res acc)]
     [else
      (call-with-values
          (lambda ()
            (proc (car l)))
        (lambda (a b)
          (inner (cdr l)
                 (cons a res)
                 (cons b acc))))]))
  (inner l '() '()))
(define-public (% s)
  (string->symbol (format #f "%~a" (symbol->string s))))
(define-public (%* s) (string->symbol (format #f "%*~a" (symbol->string s))))
;; #x00020011 #x00000009
(define (dump-ins bv start)
  (let* ([len (bytevector-s16-native-ref bv start)]
         [op-code (bytevector-s16-native-ref bv (+ 2 start))])
    1))
(define-public (map-acc f l)
  (cond
   [(null? l) (values '() '())]
   [else (receive (a b) (f (car l))
           (receive (a1 b1) (map-acc f (cdr l))
             (values (append a a1)
                     (cons b b1))))]))
