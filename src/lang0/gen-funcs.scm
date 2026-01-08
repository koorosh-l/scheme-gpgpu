(define-module (lang0 gen-funcs)
  #:use-module (utils)
  #:use-module (lang0 utils)
  #:use-module ((srfi srfi-1) #:select (partition every))
  #:use-module (srfi srfi-26)
  #:use-module (ice-9 match))

(define (primitive-op->op-code op type)
  (match op
    [':= 'op-store]
    ['** 'op-load]
    ['+ (case type
          [(f16 f32 f64) 'op-f-add]
          [(i8 i16 i32 i64 u8 u16 u32 u64) 'op-i-add]
          [else "error unknown type" op type])]
    ['- (case type
          [(f16 f32 f64) 'op-f-sub]
          [(i8 i16 i32 i64 u8 u16 u32 u64) 'op-i-sub]
          [else "error unknown type" op type])]
    ['* (case type
          [(f16 f32 f64) 'op-f-mul]
          [(i8 i16 i32 i64 u8 u16 u32 u64) 'op-i-mul]
          [else "error unknown type" op type])]
    ['/ (case type
          [(f16 f32 f64) 'op-f-div]
          [(i8 i16 i32 i64 u8 u16 u32 u64) 'op-i-div]
          [else "error unknown type" op type])]
    [_ (error "uknonw op" op)]))

(define (spirv-apply type sexp)
  (define (id? e) (match e [('% i) e] [_ #f]))
  (define (flat? e)
    (every (lambda (i)
             (or (number? i)
                 (and
                  (list? i)
                  (equal? (car i) '%))))
           e))
  (define (bin-app mnem rec)
    (match-let ([(rid a b) rec])
      `(,rid ,(and type `(% ,type))
             ,mnem
             ,a
             ,b)))
  (map (cut bin-app (primitive-op->op-code (car sexp) type) <>)
       (binarize (cdr sexp))))

(define-public (gen-funcs-pass prog asm env)
  (define (header name args)
    `((,name (% void) op-function 0 (% ,(cons 'void args)))
      ,@(map (match-lambda
               [(name type)
                `(,name (% ,type)
                        op-function-parameter)])
             args)))
  (define (typeof e env)
    (match e
      [(or (? exact-integer? a) ('get-gid a)) 'u64]
      [(':= ('% name) rest ...) (assoc-ref env name)]
      [('deref name ix) (cddr (assoc-ref env name))]
      [(op r* ...) (apply dominate (map (cut typeof <> env) r*))]
      [_ 'void]))

  (define (gen-body x)
    (receive (asm args)
        (map-acc
         (lambda (i)
           (match i
             [(? number? n)
              (let ([i (id)])
                (values `((,i (% f32) op-constant ,n)) `(% ,i)))]
             [(% e) (values '() i)]
             [(rator rand* ...) (let ([res (gen-body i)])
                                  (values res `(% ,(get-rid res))))]))
         (cdr x))
      (append asm (spirv-apply 'f32 (cons (car x) args)))))

  (define (gen-func func)
    (match func
      [('def-kernel name args body ...)
       (append (header name args)
               `((,(id) #f op-label))

               `((#f #f op-return)
                 (#f #f op-function-end)))]))
  (receive (funcs rest)
      (partition (match-lambda [('def-kernel . _) #t] [_ #f]) prog)
    (apply append (map gen-func funcs))))
