(define-module (spirv tables))

(define-public caps-tbl
  `(matrix
    shader
    gemetry
    tessellation
    addresses
    linkage
    kernel
    vector16
    float16buffer
    float16
    float64
    int64
    int64atomics
    image-basic
    image-rw
    image-mimap
    pipes
    groups
    device-enq
    literal-sampler
    atomic-storage
    int16
    tessellation-point-size
    gemetry-point-size
    image-gather-extended
    storage-image-multisample
    uniform-buffer-array-dynamic-indexing
    sampled-image-array-dynamic-indexing
    storage-buffer-array-dynamic-indexing
    storage-image-array-dynamic-indexing))
(define caps-tbl
  (map cons caps-tbl (iota (length caps-tbl))))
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

(define storage-cls-tbl
  `((const . 0)
    (input . 1)
    (workgroup . 4)))

(define-public (resolve-keyword name)
  (or
   (if (assoc-ref exec-mode-tbl name)
       (car (assoc-ref exec-mode-tbl name))
       #f)
   (assoc-ref caps-tbl name)
   (assoc-ref storage-cls-tbl name)))

(define-public op-codes-tbl
  `((op-nop #f #f #f 0) ;; mnem has-type? resid? var-ars? op-code arg-checker
    (op-mem-model #f #f #f 14)

    (op-type-void #f #t #f 19)
    (op-type-bool #f #t #f 20)
    (op-type-int  #f #t #f 21
                  (width . width?)
                  (sig . sig?))
    (op-type-float #f #t #f 22
                   (width . width?))
    (op-type-vector #f #t #f 23
                    (comp-type . type?)
                    (comp-count . width?))
    (op-type-matrix #f #t #f 24
                    (col-type . type?)
                    (col-count . width?))
    (op-type-pointer #f #t #f 32
                     (storage . storage?)
                     (type . type?))
    (op-constant #t #t #f 43
                 (val . number?))
    (op-variable #f #t #t 59
                 (tyep . type?)
                 (storage . storage?)
                 (val . val?))

    (op-load #f #t #f 61
             (res-type . res-type?)
             (rid ))
    (op-store  62)
    (op-f-add #f #f #f 129)
    (op-f-mul #f #f #f 133)
    (op-entry-point #f #f #t 15
                    (exec-mode . ,exec-mode?)
                    (func . func-id?)
                    (name . name?)
                    (id . interface-id?))
    (op-capability #f #f #f 17
                   (cap . ,cap?))
    (op-type-function #f #f #f 33 ())
    (op-function #f #f #f 54 ())
    (op-function-parameter #f #f #f 55 ())
    (op-function-end #f #f #f 56 ())
    (op-function-call)))
(define-public (op-lookup mnem) (assoc-ref op-codes-tbl mnem))
(define-public (op-has-type? rec) (list-ref rec 0))
(define-public (op-has-resid? rec) (list-ref rec 1))
(define-public (op-var-args? rec) (list-ref rec 2))
(define-public (op-code rec) (list-ref rec 3))
(define-public (checkers rec) (map cdr (cdddr rec)))
