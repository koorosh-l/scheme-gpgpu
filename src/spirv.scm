(define-module (spirv)
  #:use-module (srfi srfi-9))


(define (iden->str sym)
  (string-append "%" (symbol->string sym)))

(define (name->str sym)
  (apply string-append
	 (map string-capitalize
	      (string-split (symbol->string sym)
			    (lambda (c) (char=? c #\-))))))

(define-syntax def-sv-no-res
  (lambda (x)
    (define conv identity)
    (syntax-case x ()
      [(_ name arg* ...)
       #`(define-public (name arg* ...)
	   (string-append (name->str 'name)
			  " "
			  (format #f "~a " arg*)
			  ...
			  "\n"))])))

(define-syntax def-sv
  (syntax-rules ()
      [(_ name arg* ...)
       (define-public (name res arg* ...)
	   (string-append "%"
			  (format #f "~a " res)
			  " = "
			  (name->str 'name)
			  " "
			  (format #f "~a " arg*)
			  ... "\n"))]))

;; (time->str (- (current-time) 1761464211))
(def-sv-no-res op-capability name)
(def-sv-no-res op-entry-point exec-mode func name)

(def-sv op-mem-model add mem)
(def-sv op-type-int len sig)
(def-sv op-type-float len)
(def-sv op-type-bool)
(def-sv op-type-void)
(def-sv op-type-pointer storage type)
(def-sv op-variable type storage)
(def-sv op-variable-init type storage val)

(def-sv-no-res op-store pointer object mem-ops)
(def-sv-no-res op-store+1 pointer object mem-ops more)

(def-sv op-load pointer )
(def-sv op-i-add type i1 i2)
(def-sv op-f-add type i1 i2)
;; (def-sv op-entry-point fragment name)
