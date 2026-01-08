(define-module (lang0 gen-types)
  #:use-module (utils)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:select (filter-map fold fold-right lset-adjoin)))

(define primitive-types `(bool
                          f16 f32 f64
                          u8 u16 u32 u64
                          void))
(define (adjoin l e)
  (lset-adjoin equal? l e))

(define-public (gen-types-pass prog asm env)
  (define pointer? (match-lambda [('** _ _) #t] [_ #f]))
  (define (primitive? a) (member a primitive-types))
  (define (pointer-base-type l)
    (match l
      [('** strg (? symbol? type)) type]
      [('** strg p) (pointer-base-type p)]
      [_ l]))

  (define (gen-type-sig sym)
    (case sym
      [(bool) '(bool #f op-type-bool)]
      [(void) '(void #f op-type-void)]
      [(u8)  '(u8  #f op-type-int 8   0)]
      [(u16) '(u16 #f op-type-int 16  0)]
      [(u32) '(u32 #f op-type-int 32  0)]
      [(u64) '(u64 #f op-type-int 64  0)]
      [(f16) '(f16 #f op-type-float 16)]
      [(f32) '(f32 #f op-type-float 32)]
      [(f64) '(f64 #f op-type-float 64)]
      [else (error "unknown type" sym)]))
  (define (gen-ptype-sig ptype)
    (match ptype
      [('** strg sym)
       `(,(cdr ptype) #f op-type-pointer
         ,strg
         (% ,sym))]))

  (define always `((u64 #f op-type-int 64 0)
                   (void #f op-type-void)
                   (v3u64 #f op-type-vector (% u64) 3)
                   (*v3u64 #f op-type-pointer input (% v3u64))
                   (invo_id (% *v3u64) op-variable input)))
  (define func-signatures
    (fold (mml
           [(('def-kernel _ args _) rest)
            (adjoin rest `(void ,@args))]
           [(_ rest) rest])
          '()
          prog))
  (define all-types
    (fold-right (mml
                 [(('def-const _ type _) rest) (lset-adjoin equal? rest type)]
                 [(('def-kernel _ args _) rest) (fold-right (lambda (a b) (adjoin b a))
                                                            rest
                                                            (map cadr args))]
                 [(('defun _ return args _) rest) rest] ;;tbi
                 [(_ rest) rest])
                (map car always)
                prog))
  (define primitives
    (filter-map (lambda (a)
                  (match a
                    [('** _ _) (pointer-base-type a)]
                    [(? primitive? t) t]
                    [_ #f]))
                all-types))

  (define e
    (fold-right (mml
                 [(('def-const  name type _) rest) `((,name . ,type) . ,rest)]
                 [(('def-kernel name args _) rest)
                  (append
                   (map (mml
                         [((a type)) `((,name ,a) . ,type)])
                        args)
                   rest)]
                 [(('defun name return args _) rest) rest] ;;tbi
                 [(_ rest) rest])
                '()
                prog))

  (values prog
          (append
           asm
           (fold (mml [(t rest) (adjoin rest (gen-type-sig t))])
                 always
                 primitives)
           (map gen-ptype-sig (filter pointer? all-types))
           (map (lambda (sig)
                  (match sig
                    [(ret . args)
                     `(,sig #f op-type-function
                            ,@(map (match-lambda
                                     [(and (_ p) (name ('** strg type)))
                                      `(% ,(cdr p))]
                                     [(name type) `(% ,type)])
                                   args))]))
                func-signatures))
          (append e env)))
