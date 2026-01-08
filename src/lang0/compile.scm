;;a flat language
(define-module (lang0 compile)
  #:use-module (lang0 allocate-vars)
  #:use-module (lang0 comptime-arithmatic)
  #:use-module (lang0 gen-consts)
  #:use-module (lang0 gen-entry-points)
  #:use-module (lang0 gen-funcs)
  #:use-module (lang0 gen-types)
  #:use-module (lang0 static-passes)
  #:use-module (spirv assembler)
  #:use-module (utils)
  #:use-module (srfi srfi-26)
  #:use-module (ice-9 match))

(define (numify) (@@ (spirv assembler) numberify-ids-pass))

(define (uniq-var-pass prog)
  (match prog
    [() prog]
    [(('define name type val) exp* ...)
     (let ([new (gensym (symbol->string name))])
       `((define ,new ,type ,val)
         ,@(uniq-var-pass (sub name new exp*))))]
    [(exp exp* ...) `(,exp ,@(uniq-var-pass exp*))]))

(define (pass-compose . passes)
  (apply compose (reverse passes)))

(define-public (compile0 prog)
  (define pipe-line
    (pass-compose
     comptime-arithmatic-pass
     enable-caps-pass
     exec-modes-pass
     gen-entry-points-pass
     (lambda (prog asm) (values prog asm '()))
     ;; gen-decor-pass
     gen-types-pass
     allocate-vars-pass
     gen-consts-pass
     gen-funcs-pass
     (lambda (p a e) a)
     ))
  (pipe-line prog))
