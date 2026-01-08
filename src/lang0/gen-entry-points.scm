(define-module (lang0 gen-entry-points)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:select (filter-map)))

(define-public (gen-entry-points-pass prog asm)
  (let ([nms (filter-map (match-lambda
                           [('def-kernel name args . body)
                            `(,name  . ,(gensym "ent_"))]
                           [else #f])
                         prog)])
    (values prog
            (append asm
                    (filter-map (match-lambda
                                  [('def-kernel name args . body)
                                   `(#f #f op-entry-point kernel
                                        (% ,name)
                                        ,(symbol->string name)
                                        %invo_id)]
                                  [_ #f])
                                prog))
            '())))
