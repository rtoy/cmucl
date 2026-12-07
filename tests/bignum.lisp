;;; Tests for the bignum operations

(defpackage :bignum-tests
  (:use :cl :lisp-unit))

(in-package #:bignum-tests)

(define-test hd-mult.same-size
  "Test bignum multiplier"
  (:tag :bignum-tests)
  ;; x and y are randomly generated 128 integers. No particular reason
  ;; for these values, except that they're bignums.
  (let ((x 248090201001762284446997112921270181259)
	(y 313102667534462314033767199170708979663)
	(prod 77677703722812705876871716049945873590003455155145426220435549433670954735717))
    ;; Verify the we get the right results for various signed values of x and y.
    (assert-equal prod (* x y))
    (assert-equal (- prod) (* (- x) y))
    (assert-equal (- prod) (* x (- y)))
    (assert-equal prod (* (- x) (- y)))
    ;; Nake sure it's commutative
    (assert-equal prod (* y x))
    (assert-equal (- prod) (* y (- x)))
    (assert-equal (- prod) (* (- y) x))
    (assert-equal prod (* (- y) (- x)))))

(define-test hd-mult.diff-size
  "Test bignum multiplier"
  (:tag :bignum-tests)
  ;; x is a randomly generated bignum.  y is a small bignum.
  (let ((x 248090201001762284446997112921270181259)
	(y (1+ most-positive-fixnum))
	(prod 133192412470079431258262755675409306410924638208))
    ;; Verify the we get the right results for various signed values of x and y.
    (assert-equal prod (* x y))
    (assert-equal (- prod) (* (- x) y))
    (assert-equal (- prod) (* x (- y)))
    (assert-equal prod (* (- x) (- y)))
    ;; Nake sure it's commutative
    (assert-equal prod (* y x))
    (assert-equal (- prod) (* y (- x)))
    (assert-equal (- prod) (* (- y) x))
    (assert-equal prod (* (- y) (- x)))))


(define-test hd-mult.random
  "Test bignum multiplier with random values"
  (:tag :bignum-tests)
  (let ((rng (kernel::make-random-object :state (kernel:init-random-state)
					 :rand 0
					 :cached-p nil))
	(range (ash 1 128)))
    (flet ((gen-bignum (x sign)
	     (do ((r (random x rng) (random x rng)))
		 ((typep r 'bignum)
		  (if (zerop sign)
		      r
		      (- r))))))
      (dotimes (k 100)
	(let* ((r1 (gen-bignum range (random 2 rng)))
	       (r2 (gen-bignum range (random 2 rng)))
	       (prod-knuth (bignum::classical-multiply-bignums-knuth r1 r2))
	       (prod-hd (bignum::classical-multiply-bignums r1 r2)))
	  (assert-equal prod-knuth prod-hd r1 r2))))))


;; Just for simple timing tests so we can redo the timing tests if needed.
#+nil
(define-test hd-timing
  "Test execution time"
  (:tag :bignum-tests)
  (let ((rng (kernel::make-random-object :state
					 (kernel:init-random-state)
					 :rand 0 :cached-p nil))
	(range (ash 1 128))
	(reps 10000))
    (flet ((gen-bignum (x sign)
	     (do ((r (random x rng) (random x rng)))
		 ((typep r 'bignum)
		  (if (zerop sign)
		      r (- r))))))
      (let* ((r1 (gen-bignum range 1))
	     (r2 (gen-bignum range 1)) res)
	(time
	 (dotimes (k reps)
	   (declare (fixnum k))
	   (setf res (bignum::classical-multiply-bignums-knuth r1 r2))))
	(print res)
	(time
	 (dotimes (k reps)
	   (declare (fixnum k))
	   (setf res (bignum::classical-multiply-bignums r1 r2))))
	(print res)))))

(define-test dpb-bignum
    (:tag :issues)
  ;; DPB and DEPOSIT-FIELD into a bignum must give the same result as
  ;; shifting and masking, for positive and negative bignums and new
  ;; bytes, and for fields that start on, cross, or extend past digit
  ;; boundaries.  The result must be normalized.
  (flet ((dpb-ref (new size pos x)
	   (let ((mask (1- (ash 1 size))))
	     (logior (logand x (lognot (ash mask pos)))
		     (ash (logand new mask) pos))))
	 (deposit-field-ref (new size pos x)
	   (let ((mask (ash (1- (ash 1 size)) pos)))
	     (logior (logand new mask)
		     (logand x (lognot mask))))))
    (dolist (x (list (- (ash 1 31))
		     (ash 1 31)
		     (1- (ash 1 32))
		     (ash 1 40)
		     (1- (ash 1 100))
		     (- (ash 1 100))
		     #x123456789abcdef0123456789abcdef
		     (- #x123456789abcdef0123456789abcdef)
		     (- (ash 1 64))))
      (dolist (new (list 0 1 -1 #x5a (- #x5a) (1- (ash 1 40)) (- (ash 1 70))
			 #x123456789abcdef0123456789abcdef))
	(dolist (size '(0 1 31 32 33 64 65 100 200))
	  (dolist (pos '(0 1 31 32 33 63 64 65 99 100 150 300))
	    (assert-eql (dpb-ref new size pos x)
			(dpb new (byte size pos) x)
			new x size pos)
	    (assert-eql (deposit-field-ref new size pos x)
			(deposit-field new (byte size pos) x)
			new x size pos)))))))

(define-test dpb-bignum-consing
    (:tag :issues)
  ;; Depositing a small field must cons only the result, about 125 KB
  ;; here.
  (let ((x (ash 1 1000000)))
    (let ((start (ext:get-bytes-consed)))
      (dpb #xff (byte 8 999000) x)
      (assert-true (< (- (ext:get-bytes-consed) start) 130000)))
    (let ((start (ext:get-bytes-consed)))
      (deposit-field -1 (byte 8 999000) x)
      (assert-true (< (- (ext:get-bytes-consed) start) 130000)))))
