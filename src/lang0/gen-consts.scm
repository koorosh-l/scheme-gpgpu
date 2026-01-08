(define-module (lang0 gen-consts)
  #:use-module ((srfi srfi-1) #:select (partition))
  #:use-module (utils)
  #:use-module (ice-9 match))
(define-public (gen-consts-pass prog asm env)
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
                            `(,name (% ,type) op-constant ,val)])
                         consts))
            env)))
