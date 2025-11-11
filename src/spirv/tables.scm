(define-module (spirv tables))

(define-public caps-tbl `())
(define-inlinable (cap? code) (assoc-ref caps-tbl code))

(define-public exec-mode-tbl
  `((vertex 0  shader)
    (tessellation-control 1 tessellation)
    (tessellation-evaluation 2 tessellation)
    (geometry 3  geometry)
    (fragment 4  shader)
    (glcompute 5 shader)
    (kernel 6 kernel)))
(define (exec-mode? mode) (assoc-ref exec-mode-tbl mode))

(define-public op-codes-tbl
  `((op-nop #f #f 0) ;; mnem resid? var-ars? op-code arg-checker
    (op-mem-model #f #f 14)

    (op-type-void  #t #f 19)
    (op-type-bool  #t #f 21)
    (op-type-int   #t #f 21
                   (width . width?)
                   (sig . sig?))
    (op-type-float #t #f 22
                   (width . width?))
    (op-type-vector #t #f
                    (comp-type . type?)
                    (comp-count . width?))
    (op-type-matrix #t #f
                    (col-type . type?)
                    (col-count . width?))
    (op-type-pointer #t #f
                     (storage . storage?)
                     (type . type?))
    (op-variable #t #t 59
                 (tyep . type?)
                  (storage . storage?)
                  (val . val?))

    (op-load #t #f 61
             (res-type . res-type?)
             (rid ))
    (op-store 62)
    (op-entry-point #f #t 15
                    (exec-mode . ,exec-mode?)
                    (func . func-id?)
                    (name . name?)
                    (id . interface-id?))
    (op-capability #f #f 17
                   (cap . ,cap?)))
