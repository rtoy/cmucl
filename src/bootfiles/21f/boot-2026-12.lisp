;; Bootstrap file for using the xoroshiro assembly routine on sparc.
;;
;; The host compiler needs the defknown and the VOP for
;; KERNEL::RANDOM-XOROSHIRO-UPDATE to compile code/rand-xoroshiro.lisp.

#+sparc-v9
(in-package "SPARC")

#+(and random-xoroshiro sparc-v9)
(defknown kernel::random-xoroshiro-update ((simple-array double-float (2)))
  (values (unsigned-byte 32) (unsigned-byte 32))
  (movable))

;; DEFINE-ASSEMBLY-ROUTINE isn't in the core, so load it.
#+(and random-xoroshiro sparc-v9)
(load "target:assembly/assemfile")

;; Since C::*DO-ASSEMBLY* is NIL, this just defines the VOP that calls
;; the assembly routine.
#+(and random-xoroshiro sparc-v9)
(define-assembly-routine
  (xoroshiro-update
   (:translate kernel::random-xoroshiro-update)
   (:return-style :raw)
   (:cost 30)
   (:policy :fast-safe)
   (:arg-types simple-array-double-float)
   (:result-types unsigned-num unsigned-num))
  ((:arg state descriptor-reg a0-offset)
   (:res r1 unsigned-reg nl1-offset)
   (:res r0 unsigned-reg nl0-offset)
   (:temp s0 unsigned-reg nl2-offset)
   (:temp s1 unsigned-reg nl3-offset)
   (:temp t0 unsigned-reg nl4-offset)
   (:temp t1 unsigned-reg nl5-offset)))

(in-package "CL-USER")
