(define-module (lang0 static-passes))

(define-public (enable-caps-pass prog)
  (values prog
          `((#f #f op-capability addresses)
            (#f #f op-capability kernel)
            (#f #f op-capability int64)
            (#f #f op-capability 39) ;; update asm
            (#f #f op-capability 22)
            (#f #f op-capability 9)
            (#f #f op-capability 10))))

(define-public (exec-modes-pass prog asm)
  (values
   prog
   (append asm `((#f #f op-mem-model 2 2)))))
