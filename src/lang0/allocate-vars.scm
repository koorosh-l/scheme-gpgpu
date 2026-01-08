;;wip might be unnecessary for lang0
(define-module (lang0 allocate-vars)
  #:use-module (utils)
  #:use-module ((srfi srfi-1) #:select (every partition))
  #:use-module (ice-9 match))
;; update for the new %
(define (get-rid e) (caar (reverse e))) ;; get the last resualt id in a group of instructions
(define (as-pairs i l)
  (match l
    [() '()]
    [(s) `((,s ,i))]
    [(a b) `((,a ,b))]
    [(a b . rest) (append (as-pairs i `(,a ,b))
                          (as-pairs i rest))]))
(define (binarize rands)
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
  (reduce (inner rands '()))
  )
(define (resolve . args)
  (match (car args)
    ['+ 'op-f-add]
    ['* 'op-f-mul]))
(define (width sym)
  (define l (string->number (string-drop (symbol->string sym) 1)))
  (if (<= l 32) 1 2))
(define (uniq l)
  (cond
   [(null? l) l]
   [(member (car l) (cdr l)) (uniq (cdr l))]
   [else (cons (car l) (uniq (cdr l)))]))
(define (get-numerical-consts e)
  (cond
   [(null? e) '()]
   [(pair? (car e)) (append (get-numerical-consts (car e))
                            (get-numerical-consts (cdr e)))]
   [(number? (car e)) (cons (car e) (get-numerical-consts (cdr e)))]
   [else (get-numerical-consts (cdr e))]))
(define (math->spirv type e)
  (define (flat? e)
    (every (lambda (i)
             (or (number? i)
                 (and
                  (list? i)
                  ;; (char=? #\% (string-ref (symbol->string i) 0))
                  (equal? (car i) '%)
                  )))
           e))
  (define (bin-app mnem rec)
    (match rec
      [(rid a b) `(,rid (% ,type) ,mnem
                        ,a
                        ,b)]))

  (define consts (map (lambda (a)
                        (cons a (gensym "const_")))
                      (uniq (get-numerical-consts e))))
  (define prelude
    (map (lambda (a)
           `(,(cdr a)
             (% ,type)
             op-constant
             ,(car a)))
         consts))
  (define (rep-consts e)
    (tree-map (lambda (i)
                (if (assoc-ref consts i)
                    `(% ,(assoc-ref consts i))
                    i))
              e))
  (define res '())
  (define tmp
    (if (flat? (cdr e)) (cdr e)
        (map (lambda (i)
               (cond
                [(pair? i)
                 (let ([r (math->spirv type i)])
                   (set!
                    res
                    (append r
                            res))
                   (get-rid r))]
                [else i]))
             (cdr e))))
  (append prelude
          (rep-consts res)
          (rep-consts
           (map (lambda (j)
                  (bin-app (resolve (car e)) j))
                (binarize tmp)))))
(define (expand-literal wc val)
  (reverse
   (map (lambda (i)
          (logand (ash val (* 4 -8 i)) #xffffffff))
        (iota wc))))
(define-public (allocate-vars-pass prog asm env)
  (define (has? e ids)
    (cond
     [(null? ids) #f]
     [(equal? (car ids) e) #t]
     [else (has? e (cdr ids))]))
  (define (uniq-defs? defs)
    (cond
     [(null? defs) #t]
     [(has? (car defs) (cdr defs)) #f]
     [else (uniq-defs? (cdr defs))]))
  (receive (defs rest)
      (partition (match-lambda
                   [('define name type class . val) #t]
                   [else #f])
                 prog)
    (when (not (uniq-defs? (map cadr defs))) (throw 'double-defs))
    (values
     rest
     (append asm
             (apply append
                    (map (match-lambda
                           [('define name type class val)
                            (if (number? val)
                                (let ([id (gensym "allovar_")])
                                  `((,id ,(% type) op-constant ,@(reverse (expand-literal (width type) val)))
                                    (,name ,(%* type) ;;
                                           op-variable
                                           ,class
                                           ,(% id))))
                                (let ([res (math->spirv type val)])
                                  `(,@res
                                    (,name ,(% type) op-variable ,class ,(% (get-rid res))))))]
                           [('define name type class)
                            `((,name ,(%* type) op-variable ,class))]
                           [else (throw 'wtf)])
                         defs)))
     env)))
