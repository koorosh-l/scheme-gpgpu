;;a flat language
(define-module (lang0 compile)
  #:use-module (spirv)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:select (find))
  #:export (compile0))

(define compute-prologue
  (string-append
   (op-capability 'Address)
   (op-capability 'Kernel)

   (op-type-bool 'bool)

   (op-type-int 'u8 8 0)
   (op-type-int 'u16 16 0)
   (op-type-int 'u32 32 0)
   (op-type-int 'u64 64 0)
   (op-type-int 'u128 128 0)

   (op-type-int 'i8 8 1)
   (op-type-int 'i16 16 1)
   (op-type-int 'i32 32 1)
   (op-type-int 'i64 64 1)
   (op-type-int 'i128 128 1)
   (op-type-float 'f32 32)
   (op-type-float 'f64 64)))
;; (define (type-id->spir-str type-id)
;;   (match type-id
;;     [(name 'bool value)]

;;     [(name 'u8   value)]
;;     [(name 'u32  value)]
;;     [(name 'u32  value)]
;;     [(name 'u32  value)]
;;     [(name 'u128 value)]

;;     [(name 'i8   value)]
;;     [(name 'i32  value)]
;;     [(name 'i32  value)]
;;     [(name 'i32  value)]
;;     [(name 'i128 value)]

;;     [(name 'f32  value)]
;;     [(name 'f32  value)]
;;     ))

;; vars
;; (name storage_class type)

(define (idgen)
  (define i 0)
  (lambda ()
    (define ret i)
    (set! i (1+ i))
    (string->symbol (format #f "%i~a" i))))
(define f (idgen))
(define (id . r) (f))


(define (type->spir-id t) (string-append "%" (symbol->string t)))

(define (allocate-vars vars)
  (map (match-lambda
         [(name storage-class type)
          (op-type-pointer name
                           storage-class
                           (type->spir-id  type))])
       vars))

(define (def->spir exp)
  (match exp
    [('define name 'bool value) (op-variable name '%bool 'Input)]

    [('define name 'u8   value) (op-variable name '%u8 'Input)]
    [('define name 'u16  value) (op-variable name '%u16 'Input)]
    [('define name 'u32  value) (op-variable name '%u32 'Input)]
    [('define name 'u64  value) (op-variable name '%u64 'Input)]
    [('define name 'u128 value) (op-variable name '%u128 'Input)]

    [('define name 'i8   value) (op-variable name '%i8 'Input)]
    [('define name 'i16  value) (op-variable name '%i16 'Input)]
    [('define name 'i32  value) (op-variable name '%i32 'Input)]
    [('define name 'i64  value) (op-variable name '%i64 'Input)]
    [('define name 'i128 value) (op-variable name '%i128 'Input)]

    [('define name 'f32  value) (op-variable name '%f32 'Input)]
    [('define name 'f64  value) (op-variable name '%f64 'Input)]
    [_ exp]))

(define compile-exp identity)

(define (compile-compute-module prog)
  (map compile-exp
       prog))

(define (sub old new x)
  (cond
   [(null? x) '()]
   [(pair? (car x)) (cons (sub old new (car x)) (sub old new (cdr x)))]
   [(equal? old (car x)) (cons new (sub old new (cdr x)))]
   [else (cons (car x) (sub old new (cdr x)))]))
;; (define (lookup-sym tbl name) (assoc-ref  name))
;; (define (symtbl-add tbl name storage-class type)
;;   (if (lookup-sym name tbl)))

(define (uniq-var-pass prog)
  (match prog
    [() prog]
    [((define name type val) exp* ...)
     (let ([new (gensym (symbol->string name))])
       `((define ,new ,type ,val)
         ,@(uniq-var-pass (sub name new exp*))))]
    [(exp exp* ...) `(,exp ,@(uniq-var-pass exp*))]))

(define (op-lookup sym)
  (match sym
    ['+ op-f-add]))

(define (as-pairs i l)
  (match l
    [() '()]
    [(s) `((,s ,i))]
    [(a b) `((,a ,b))]
    [(a b . rest) (append (as-pairs i `(,a ,b))
                          (as-pairs i rest))]))

(define (binarize iden rands)
  (define (reduce l)
    (reverse
     (let loop ([l l] [res '()])
       (match l
         [() res]
         [((rid id '$) . rest)
          (loop (sub rid id rest)
                res)]
         [else (loop (cdr l)
                     (cons (car l) res))]))))
  (define (inner rands res)
    (cond
     [(null? (cdr rands)) res]
     [else
      (let* ([p (as-pairs iden rands)]
             [ids (map id p)])
        (inner ids
               (append res
                       (map (lambda (a b)
                              (cons b a))
                            p ids))))]))
  (reduce (inner rands '())))
;; (binarize (iota 5 1) '())

(define (expr->spirv e)
  (match e
    [(rand rator rator* ...) (apply (op-lookup rand) (cons rator rator*))]))

;; (define (make-symtable prog)
;;   (define (inner prog tbl lvl)
;;     (match prog
;;       [() tbl]
;;       [((define name type)) '()]
;;       ))
;;   (inner prog '() 0))
;; central dispatch todo
(define (many func) (lambda (prog) (map func prog)))
(define (compile0 exp module)
  ((compose uniq-var-pass
            (lambda (e) (map def->spir e)))
   exp))
