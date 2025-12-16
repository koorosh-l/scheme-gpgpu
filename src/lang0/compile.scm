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
  #:use-module (spirv assembler)
  #:export (compile0))

(define (width sym)
  (define l (string->number (string-drop (symbol->string sym) 1)))
  (if (<= l 32)
      1
      2))
(define (uniq l)
  (cond
   [(null? l) l]
   [(member (car l) (cdr l)) (uniq (cdr l))]
   [else (cons (car l) (uniq (cdr l)))]))
(define (idgen)
  (define i 0)
  (lambda ()
    (define ret i)
    (set! i (1+ i))
    (string->symbol (format #f "%i~a" i))))
(define f (idgen))
(define (id . r) (f))

(define (sub old new x)
  (cond
   [(null? x) '()]
   [(pair? (car x)) (cons (sub old new (car x)) (sub old new (cdr x)))]
   [(equal? old (car x)) (cons new (sub old new (cdr x)))]
   [else (cons (car x) (sub old new (cdr x)))]))
(define (uniq-var-pass prog)
  (match prog
    [() prog]
    [(('define name type val) exp* ...)
     (let ([new (gensym (symbol->string name))])
       `((define ,new ,type ,val)
         ,@(uniq-var-pass (sub name new exp*))))]
    [(exp exp* ...) `(,exp ,@(uniq-var-pass exp*))]))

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

(define (many func) (lambda (prog) (map func prog)))

(define (resolve . args)
  (match (car args)
    ['+ 'op-f-add]
    ['* 'op-f-mul]))
(define (get-numerical-consts e)
  (cond
   [(null? e) '()]
   [(pair? (car e)) (append (get-numerical-consts (car e))
                            (get-numerical-consts (cdr e)))]
   [(number? (car e)) (cons (car e) (get-numerical-consts (cdr e)))]
   [else (get-numerical-consts (cdr e))]))
(define (get-rid e) (caar (reverse e))) ;; get the last resualt id in a group of instructions

(define (type-len sym)
  (match sym
    [(or 'u8 'u16 'u32 'f16 'f32) 1]
    [(or 'f64 'u64) 2]))
(define (tlit->wlist type val)
  (define bv (make-bytevector (* 4 (type-len type)) 0))
  ((match type
     ['s32 bytevector-s32-set!])
   ))
(define (expand-literal wc val)
  (reverse
   (map (lambda (i)
          (logand (ash val (* 4 -8 i)) #xffffffff))
        (iota wc))))
;; (define (m->spv type e)
;;   (define (bin-app mnem rec)
;;     (match rec
;;       [(rid a b) `(,rid ,(% type) ,mnem
;;                         ,a
;;                         ,b)]))
;;   (define res '())
;;   (define numericals
;;     (map (lambda (n)
;;            (cons n (gensym "num_")))
;;          (uniq (filter number? e))))

;;   (define fltnd
;;     (map (lambda (i)
;;            (if (list? i)
;;                (begin
;;                  (let ([tmp (m->spv type i)])
;;                    (set! res (append res tmp))
;;                    (get-rid (lnr tmp))))
;;                i))
;;          (map (lambda (i)
;;                 (if (assoc-ref numericals i)
;;                     (assoc-ref numericals i)
;;                     i))
;;               (cdr e))))
;;   (append
;;    (map (lambda (i)
;;           `(,(cdr i)
;;             ,(% type)
;;             op-constant
;;             ,(car i)))
;;         numericals)
;;    '((()))
;;    (map (lambda (i) (bin-app (resolve (car e)) i))
;;         (binarize (lnr fltnd)))))
(define (math->spirv type e)
  (define (flat? e)
    (every (lambda (i)
             (or (number? i)
                 (and
                  (symbol? i)
                  (char=? #\% (string-ref (symbol->string i) 0)))))
           e))
  (define (bin-app mnem rec)
    (match rec
      [(rid a b) `(,rid ,(% type) ,mnem
                        ,a
                        ,b)]))

  (define consts (map (lambda (a)
                        (cons a (gensym "const_")))
                      (uniq (get-numerical-consts e))))
  (define prelude
    (map (lambda (a)
           `(,(cdr a)
             ,(% type)
             op-constant
             ,(car a)))
         consts))
  (define (rep-consts e)
    (tree-map (lambda (i)
                (if (assoc-ref consts i)
                    (% (assoc-ref consts i))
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

(define (gen-consts-pass prog asm env)
  (define constable-forms
    (let loop ([prog prog] [consts '()])
      (match prog
        [() consts]
        [(('def-const name type val) rest ...)
         (loop rest
               (cons `(,name ,type ,val) consts))]
        [else (loop (cdr prog) consts)])))
  (receive (consts rest)
      (partition (match-lambda
                   [('def-const name type vla) #t]
                   [else #f])
                 prog)
    (values rest
            (append asm
                    (map (match-lambda
                           [('def-const name type val)
                            `(,name ,(% type) op-constant ,val)])
                         consts))
            env)))

(define (allocate-vars-pass prog asm env)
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

(define (enable-caps-pass prog)
  (values prog
          `((#f #f op-capability addresses)
            (#f #f op-capability kernel)
            (#f #f op-capability int64)
            (#f #f op-capability 39)
            (#f #f op-capability 22)
            (#f #f op-capability 9)
            (#f #f op-capability 10))))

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

(define (exec-modes-pass prog asm)
  (values
   prog
   (append asm `((#f #f op-mem-model 2 2)))))

(define (gen-types-pass prog asm env)
  ;; (f64 #f op-type-float 64)
  ;; (*u8  #f op-type-pointer input %u8)
  (define (gen-type-sig sym)
    (case sym
      [(bool) '(bool #f op-type-bool)]
      [(u8)  '(u8  #f op-type-int 8   0)]
      [(u16) '(u16 #f op-type-int 16  0)]
      [(u32) '(u32 #f op-type-int 32  0)]
      [(u64) '(u64 #f op-type-int 64  0)]
      [(f16) '(f16 #f op-type-float 16)]
      [(f32) '(f32 #f op-type-float 32)]
      [(f64) '(f64 #f op-type-float 64)]
      [else (error "unknown type" sym)]))
  (define (gen-ptype-sig sym strg)
    `(,(string->symbol
        (string-append "*" (symbol->string sym)))
      #f
      op-type-pointer
      ,strg
      ,(% sym)))
  (define var-types
    (fold
     (lambda (a b)
       (match a
         [('define _ type strg . _)
          (let ([t (gen-type-sig type)]
                [p (gen-ptype-sig type strg)])
            (append (if (member t b) '() (list t))
                    (if (member p b) '() (list p)) b))]
         [('def-const _ type . _) ;; add checks
          `(,(gen-type-sig type) . ,b)]
         [('def-kernel _ args _)
          (fold (mml
                 [((name ('** strg ptype)) b)
                  (let ([t (gen-type-sig ptype)]
                        [p (gen-ptype-sig ptype strg)])
                    (append (if (member t b) '() (list t))
                            (if (member p b) '() (list p)) b))]
                 [((name type) b)
                  (let ([t (gen-type-sig type)])
                    (append (if (member t b) '() (list t)) b))])
                b
                t)]
         [else b]))
     '()
     prog))

  ;; update env
  (define func-types
    (filter-map
     (match-lambda
       [('def-kernel name args body)
        `(,(assoc-ref (lnr env) name)
          %void
          op-type-fun
          ction
          ,@(map
             (match-lambda
               [(_ ('** strg type))
                (% (string->symbol
                    (string-append (symbol->string strg)
                                   "_"
                                   (symbol->string type))))]
               [(_ type) (% type)])
             args))]
       [else #f])
     prog))
  (values prog
          (append asm
                  var-types
                  `((void #f op-type-void)
                    (v3u64 #f op-type-vector %u64 3)
                    (*v3u64 #f op-type-pointer input %v3u64)
                    (invo_id %*v3u64 op-variable input))
                  func-types)
          env))

(define (gen-funcs-pass prog asm env)
  (receive (funcs rest)
      (partition (match-lambda
                   [('def-kernel . _) #t]
                   [_ #f])
                 prog)
    (values funcs rest)))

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
