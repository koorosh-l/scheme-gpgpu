(define-module (spirv assembler)
  #:use-module (spirv tables)
  #:use-module (utils)
  #:use-module (rnrs bytevectors)
  #:use-module ((srfi srfi-1) #:select (take drop fold fold-right unfold filter-map))
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 match))

(define ref list-ref)

(define-inlinable (ref32 bv ix)   (bytevector-s32-ref bv ix 'little))
(define-inlinable (set32 bv ix v) (bytevector-s32-set! bv ix v 'little))

(define (iden->str sym)
  (string-append "%" (symbol->string sym)))

(define (name->str sym)
  (apply string-append
         (map string-capitalize
              (string-split (symbol->string sym)
                            (lambda (c) (char=? c #\-))))))

;;cleanup
(define (ins? a) #t)
(define (get-mnem ins)
  (when (not (ins? ins)) (throw 'invalid-ins ins))
  (if (equal? (car ins) '%)
      (list-ref ins 2)
      (car ins)))
(define (get-rid ins) (list-ref ins 1))
(define (get-type ins) (list-ref ins 3))

(define-inlinable (write-header bv max-id)
  (set32 bv 0  #x07230203)
  (set32 bv 4  #x00010600)
  (set32 bv 8  0)
  (set32 bv 12 max-id)
  (set32 bv 16 0))

(define (id? id) (and (number? id) (>= id 0) (<= id 4294967295)))

(define-inlinable (size e) (if e 1 0))

(define (wc ins)
  (+ (size (ref ins 0))
     (size (ref ins 1))
     (length (cddr ins))))
;; jenga tower: rid tid
(define (ins->bin! ins bv start)	; -> bool
  (define l (wc ins))
  (and
   (< l (expt 2 16))
   (<= (+ start l) (bytevector-length bv))
   (match-let* ([(rid tid mnem args ...) ins]
       [op-code (op-code (op-lookup mnem))])
     (set32 bv start (+ (ash l 16) op-code))
     (define offset
       (match `(,rid ,tid)
         [(#f #f) 1]
         [(and (#f i) (? (lambda a (number? i)))) (set32 bv (+ start 4) i) 2]
         [(and (i #f) (? (lambda a (number? i)))) (set32 bv (+ start 4) i) 2]
         [(i j)
          (set32 bv (+ start 4) j)
          (set32 bv (+ start 8) i) 3]))
     (for-each (lambda (ix word) (set32 bv ix word))
               (iota (- l offset) (+ start (* 4 offset)) 4)
               args))
   #t))

(define (idgen) ((lambda (i) (lambda () (define ret i) (set! i (1+ i)) i)) 0))

(define (pack-ids ids)
  (define id (idgen))
  (map (lambda (i) (cons i (id))) ids))

(define get-id
  (match-lambda
    [(rid tid r ...) rid]
    [_ #f]))
(define (get-id-count prog) (apply + (filter-map get-id prog)))

(define (to% s)
  (and s (string->symbol (format #f "%~a" s))))
(define (builtin? s)
  (and (symbol? s)
       (not (char=? #\% (string-ref (symbol->string s) 0)))))

(define (numberify-ids-pass prog)
  (define id (idgen))
  (define allocated-ids
    (filter-map get-id prog))
  (define id-tbl (map (lambda (a b)
                        `((% ,a) . ,b))
                      allocated-ids (iota (length allocated-ids) 1)))
  (define (replace i)
    (map (lambda (a)
           (match a
             [('% id) (assoc-ref id-tbl a)]
             [_ a]))
         i))
  (map (match-lambda [(id e ...) `(,(assoc-ref id-tbl `(% ,id)) ,@e)])
       (map replace prog)))

(define (resolve-keywords-pass prog)
  (let loop ([builtins (apply
                        append
                        (map (lambda (e)
                               (filter builtin? (cdddr e)))
                             prog))]
             [prog prog])
    (cond
     [(null? builtins) prog]
     [else
      (loop (cdr builtins)
            (subp (lambda (i) (equal? i (car builtins)))
                  (resolve-keyword (car builtins))
                  prog))])))

(define (check-mnem-pass prog)
  (for-each (lambda (i)
              (when (not (op-lookup i))
                (format (current-error-port)
                        "---> invalid opcode mnem ~a\n"
                        i)))
            (map (lambda (e) (list-ref e 2)) prog))
  prog)

(define (pad32str str)
  (define l (string-length str))
  (if (zero? (remainder l 4))
      str
      (string-append str (make-string (- 4 (remainder l 4)) #\null))))
(define (str->wordlist str)
  (bytevector->uint-list (string->utf8 (pad32str str)) 'little 4))
(define (destringify prog)
  (map (match-lambda
         [(r t c . rest)
          (let ([rest
                 (fold-right (lambda (a b)
                               (cond
                                [(string? a) (append (str->wordlist a) b)]
                                [else (cons a b)]))
                             '()
                             rest)])
            `(,r ,t ,c ,@rest))]
         [ins (error "assembler recieved an instruction in bad format " ins)])
       prog))


(define-public (assemble prog)
  (define opt (compose numberify-ids-pass resolve-keywords-pass destringify))
  (let* ([prog (opt prog)]
         [size (* 4 (fold (lambda (a b) (+ (wc a) b)) 5 prog))]
         [bv (make-bytevector size)]
         [max-id (1+ (length (filter-map car prog)))])
    (write-header bv max-id)
    (let loop ([ix (* 5 4)]
               [p prog])
      (cond
       [(null? p) #t]
       [else (ins->bin! (car p) bv ix)
             (loop (+ ix (* 4 (wc (car p))))
                   (cdr p))]))
    bv))

(define-public (swiss-write prog file)
  (call-with-output-file file
    (lambda (p)
      (put-bytevector
       p
       (cond
        [(list? prog) (assemble prog)]
        [(bytevector? prog) prog]
        [(string? prog) (assemble (call-with-input-file prog read))])))))
