(define-module (spirv assembler)
  #:use-module (spirv tables)
  #:use-module (utils)
  #:use-module (rnrs bytevectors)
  #:use-module ((srfi srfi-1) #:select (take drop fold unfold filter-map))
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 match))

(define-inlinable (ref32 bv ix) (bytevector-s32-ref bv ix 'little))
(define-inlinable (set32 bv ix v) (bytevector-s32-set! bv ix v 'little))

(define (iden->str sym)
  (string-append "%" (symbol->string sym)))

(define (name->str sym)
  (apply string-append
         (map string-capitalize
              (string-split (symbol->string sym)
                            (lambda (c) (char=? c #\-))))))

(define (ins? a) #t)

(define-syntax with-ins
  (lambda (x)
    (syntax-case x ()
      [(_ ins body ...)
       #`(begin
           (and
            (ins? ins)
            (let ([start (car ins)])
              (if (equal? start '%)
                  (let* ([#,(datum->syntax x 'rid)  (list-ref ins 1)]
                         [#,(datum->syntax x 'mnem) (list-ref ins 2)]
                         [#,(datum->syntax x 'args) (cdddr ins)]
                         [prop (assoc-ref op-codes-tbl #,(datum->syntax x 'mnem))])
                    (and prop
                         (let ([#,(datum->syntax x 'res?)      (list-ref prop 0)]
                               [#,(datum->syntax x 'var-args?) (list-ref prop 1)]
                               [#,(datum->syntax x 'op-code)   (list-ref prop 2)]
                               [#,(datum->syntax x 'checkers)  (map cdr (cdddr prop))])
                           body ...)))
                  (let* ([#,(datum->syntax x 'rid)  #f]
                         [#,(datum->syntax x 'mnem) start]
                         [#,(datum->syntax x 'args) (cdr ins)]
                         [prop (assoc-ref op-codes-tbl #,(datum->syntax x 'mnem))])
                    (and prop
                         (let ([#,(datum->syntax x 'res?)      (list-ref prop 0)]
                               [#,(datum->syntax x 'var-args?) (list-ref prop 1)]
                               [#,(datum->syntax x 'op-code)   (list-ref prop 2)]
                               [#,(datum->syntax x 'checkers)  (map cdr (cdddr prop))])
                           body ...)))))))])))

(define-inlinable (write-header bv max-id)
  (set32 bv 0  #x07230203)
  (set32 bv 4  #x00010600)
  (set32 bv 8  0)
  (set32 bv 12 max-id)
  (set32 bv 16 0))

(define (id? id) (and (number? id) (>= id 0) (<= id 4294967295)))

(define (wc ins)
  (with-ins ins
    (+ (if res? 0 1)
       (length args))))

(define (ins->str ins)
  (with-ins ins
    (if res?
        (format #f "~a = ~a ~a"
                res?
                (name->str mnem)
                (with-output-to-string
                  (lambda ()
                    (map (lambda (r) (display " ") (display r))
                         args))))
        (format #f "~a ~a"
                (name->str mnem)
                (with-output-to-string
                  (lambda ()
                    (map (lambda (r) (display " ") (display r))
                         args)))))))

(define (ins->bin! ins bv start)	; -> bool
  (define l (wc ins))
  (and
   (< l (expt 2 16))
   (<= (+ start l) (bytevector-length bv))
   (with-ins ins
     (set32 bv start (+ (ash l 16) op-code))
     (for-each (lambda (ix word)
                 (set32 bv ix word))
               (iota (- l 1) (+ start 4) 4)
               args))))



(define (idgen) ((lambda (i) (lambda () (define ret i) (set! i (1+ i)) i)) 0))

(define (pack-ids ids)
  (define id (idgen))
  (map (lambda (i) (cons i (id))) ids))

(define op-code-check-pass identity) ;; args count res-id
(define resid-check identity)
(define get-id
  (match-lambda
    [('% rid r ...) rid]
    [_ #f]))

(define (pack-id-pass prog) ;; tbt
  (define t prog)
  (map (match-lambda
         [(old . new)
          (set! t (sub old new t))]
         [a (throw 'fuck a)])
       (pack-ids (filter-map get-id prog)))
  t)

(define (assemble prog)
  (let* ([size (* 4 (fold (lambda (a b) (+ (wc a) b)) 5 prog))]
         [bv (make-bytevector size)])
    (write-header bv 10000)
    (let loop ([ix (* 5 4)]
               [p (prog)])
      (cond
       [(null? p) #t]
       [else (ins->bin! (car p) bv ix)
             (loop (+ ix (* 4 (wc (car p))))
                   (cdr p))]))
    bv))
