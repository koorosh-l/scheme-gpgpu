;;a flat language
(define-module (lang0 compile)
  #:use-module (rnrs bytevectors)
  #:use-module (ice-9 match)
  #:use-module (ice-9 textual-ports)
  #:use-module ((srfi srfi-1)
                #:select (find filter-map every any partition
                               fold fold-right))
  #:use-module (utils)
  #:use-module (spirv)
  #:use-module (lang0 allocate-vars)
  #:use-module (lang0 gen-consts)
  #:use-module (lang0 gen-types)
  #:use-module (lang0 static-passes)
  #:use-module (spirv assembler)
  #:export (compile0))


(define (uniq-var-pass prog)
  (match prog
    [() prog]
    [(('define name type val) exp* ...)
     (let ([new (gensym (symbol->string name))])
       `((define ,new ,type ,val)
         ,@(uniq-var-pass (sub name new exp*))))]
    [(exp exp* ...) `(,exp ,@(uniq-var-pass exp*))]))

(define (many func) (lambda (prog) (map func prog)))

(define (type-len sym)
  (match sym
    [(or 'u8 'u16 'u32 'f16 'f32) 1]
    [(or 'f64 'u64) 2]))
(define (tlit->wlist type val)
  (define bv (make-bytevector (* 4 (type-len type)) 0))
  ((match type
     ['s32 bytevector-s32-set!])
   ))

(define (make-functions-pass prog im-res op-codes)
  (values prog im-res op-codes))
;; (def-kernel axpy ((alpha f32)
;;                (x *u32)
;;                (a *u32)
;;                (return 100))

;;   )
(define (make-etnry-point ent)
  (match ent
    [('def-kernel name ((arg type-id) ...) body ...)
     (let ([func-id (gensym "entrypoint_")])
       `(#f #f op-entry-point kernel
            (% func-id)
            (symbol->string name)
            ))]
    [else (error "illegal entry point" ent)]))

;; (define def?
;;   (match-lambda
;;     [('define name type class val) #t]
;;     [else #f]))
;; (define const?
;;   (match-lambda
;;     [('def-const name type val) #t]
;;     [else #f]))
;; (define (math? e) #t)

(define (pass-compose . passes)
  (apply compose (reverse passes)))

(define (id? sym)
  (and (symbol? sym)
       (char=? #\% (string-ref (symbol->string sym) 0))))

(define (comptime-arithmatic-pass prog)
  (define (reduce1 l)
    (if (list? l)
        (call-with-values (lambda () (partition number? (cdr l)))
          (lambda (n i)
            (cond
             [(null? n) l]
             [(null? i) (primitive-eval (cons (car l) n))]
             [else  `(,(car l)
                      ,(primitive-eval (cons (car l) n))
                      ,@i)])))
        l))
  (define (reduce x)
    (reduce1 (map (lambda (e)
                    (if (list? e) (reduce e)
                        e))
                  x)))
  (match prog
    [() '()]
    [(('define name type class (val ...)) rest ...)
     (cons `(define ,name ,type ,class ,(reduce val))
           (comptime-arithmatic-pass rest))]
    [(('def-const name type (val ...)) rest ...)
     (cons `(def-const ,name ,type ,(reduce val))
           (comptime-arithmatic-pass rest))]
    [else (cons (car prog) (comptime-arithmatic-pass(cdr prog)))]))

(define (gen-entrypoints-pass prog asm)
  (let ([nms (filter-map (match-lambda
                           [('def-kernel name args . body)
                            `(,name  . ,(gensym "ent_"))]
                           [else #f])
                         prog)])
    ;; OpEntryPoint Kernel %2 "axpy" %__spirv_BuiltInGlobalInvocationId
    (values prog
            (append
             asm
             (map (match-lambda
                    [(name . sym)
                     `(#f #f op-entry-point kernel
                          ,(% sym)
                          ,(symbol->string name)
                          %invo_id)])
                  nms))
            nms)))


(define (compile0 prog)
  (define pipe-line
    (pass-compose
     comptime-arithmatic-pass
     enable-caps-pass
     exec-modes-pass
     gen-entrypoints-pass
     ;; (lambda (a b) (values a b '()))
     ;; gen-decor-pass
     gen-types-pass
     allocate-vars-pass
     gen-consts-pass
     ;; gen-funcs-pass
     (lambda (a b c) a c (lnr b))
     ))
  (pipe-line prog))
