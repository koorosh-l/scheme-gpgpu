;;;;;;;;;;;;;;;;;;;;;;;;;
(
 ;; (define a u8 input);
 (def-const c u32 (* 10 (+ 11 22 1)))
 (def-kernel axpy ((alpha f32)
		   (x (** workgroup f16))
		   (y (** workgroup f32)))
   (:= (deref x (get-gid 0))
       (+ (* (** (deref x (get-gid 0)))
	     alpha (* 100 200))
	  (** (deref y (get-gid 0))))))
 )
;;;;;;;;;;;;;;;;;;;;;;;;;
