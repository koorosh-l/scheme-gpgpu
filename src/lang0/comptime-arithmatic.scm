(define-module (lang0 comptime-arithmatic)
  #:use-module (srfi srfi-26)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:select (find filter-map every any partition
                                             fold fold-right
                                             lset-adjoin lset-union lset-intersection)))

(define (sexp-reduce x)
  (define (lookup op) (any (cut equal? <> op) '(- + * /)))
  (define (reduce1 l)
    (if (list? l)
        (if (lookup (car l))
            (call-with-values (lambda () (partition number? (cdr l)))
              (lambda (n i)
                (cond
                 [(null? n) l]
                 [(null? i) (primitive-eval (cons (car l) n))]
                 [else  `(,(car l)
                          ,(primitive-eval (cons (car l) n))
                          ;; ,(primitive-eval (cons (car l) n))
                          ,@i)])))
            l)
        l))
  (define (reduce x)
    (reduce1 (map (lambda (e)
                    (if (list? e) (reduce e) e))
                  x)))
  (reduce x))

(define-public (comptime-arithmatic-pass prog)
  (match prog
    [() '()]
    [(('define name type class (val ...)) rest ...)
     (cons `(define ,name ,type ,class ,(sexp-reduce val))
           (comptime-arithmatic-pass rest))]
    [(('def-const name type (val ...)) rest ...)
     (cons `(def-const ,name ,type ,(sexp-reduce val))
           (comptime-arithmatic-pass rest))]
    [else (cons (car prog) (comptime-arithmatic-pass (cdr prog)))]))
