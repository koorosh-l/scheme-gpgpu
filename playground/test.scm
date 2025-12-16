;;;;;;;;;;;;;;;;;;;;;;;;;
(
 (define b u64 input)
 (define asdf u64 input)
 (define a u8 input)
 (def-const c u32 (* 10 (+ 11 22 1)))
 (def-kernel axpy ((alph f32)
		   (x (** global f32))
		   (y (** global f32)))
   (:= (deref x (get-gid 0))
       (+ (* (deref x (get-gid 0))
	     alpha)
	  (deref y (get-gid 0)))))
 )
;;;;;;;;;;;;;;;;;;;;;;;;;
