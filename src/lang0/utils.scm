(define-module (lang0 utils)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:select (filter-map))
  #:export (get-rid))
(define-inlinable (get-rid e) (caar (reverse e)))

(define (idgen)
  (define i 0)
  (lambda ()
    (define ret i)
    (set! i (1+ i))
    (string->symbol (format #f "%i~a" i))))
(define f (idgen))
(define-public (id . r) (f))

(define (sub old new x)
  (cond
   [(null? x) '()]
   [(pair? (car x)) (cons (sub old new (car x)) (sub old new (cdr x)))]
   [(equal? old (car x)) (cons new (sub old new (cdr x)))]
   [else (cons (car x) (sub old new (cdr x)))]))

(define (as-pairs i l)
  (match l
    [() '()]
    [(s) `((,s ,i))]
    [(a b) `((,a ,b))]
    [(a b . rest) (append (as-pairs i `(,a ,b))
                          (as-pairs i rest))]))
(define-public (binarize rands)
  (define (reduce l)
    (reverse
     (let loop ([l l] [res '()])
       (match l
         [() res]
         [((rid id '$) . rest)
          (loop (sub (% rid) id rest)
                res)]
         [else (loop (cdr l)
                     (cons (car l) res))]))))
  (define (id . a) (gensym "binz"))
  (define (% a) `(% ,a))
  (define (inner rands res)
    (cond
     [(null? (cdr rands)) res]
     [else
      (let* ([p (as-pairs '$ rands)]
             [ids (map id p)]
             [dids (map % ids)])
        (inner dids
               (append res
                       (map (lambda (a b)
                              (cons b a))
                            p ids))))]))
  (reduce (inner rands '())))

(define get-id
  (match-lambda
    [(rid tid r ...) rid]
    [_ #f]))
(define-public (numify prog)
  (define id (idgen))
  (define allocated-ids
    (filter-map get-id prog))
  (define id-tbl (map (lambda (a b)
                        `((% ,a) . ,b))
                      allocated-ids (iota (length allocated-ids) 1)))
  (define (replace i)
    (map (lambda (a)
           (match a
             [('% id) (or (assoc-ref id-tbl a) a)]
             [_ a]))
         i))
  (map (match-lambda [(id e ...) `(,(assoc-ref id-tbl `(% ,id)) ,@e)])
       (map replace prog)))
