;; Tests of the uscale float printer.
;;
;; amd64 doesn't use it, so there's nothing to test there.

(defpackage :uscale-tests
  (:use :cl :lisp-unit))

(in-package "USCALE-TESTS")

(defun random-double ()
  "A random positive double-float, which can be a denormal."
  (kernel:make-double-float (random #x7ff00000)
			    (1+ (random (1- (ash 1 32))))))

(defun random-single ()
  "A random positive single-float, which can be a denormal."
  (kernel:make-single-float (1+ (random (1- #x7f800000)))))

(defun digits-value (k digits)
  "The value of the digit string DIGITS with the decimal point at K."
  (* (parse-integer digits)
     (expt 10 (- k (length digits)))))

(defun shortest-digits-p (f)
  "True if USCALE-FLOAT-DIGITS returns the shortest digits that read back as
  F, and the closest to F of that length.  Uses only exact arithmetic."
  (multiple-value-bind (m e)
      (integer-decode-float f)
    (let ((min-e (etypecase f
		   (single-float -149)
		   (double-float -1074))))
      ;; Undo the normalization of denormals.
      (when (< e min-e)
	(setf m (ash m (- e min-e)))
	(setf e min-e))
      (multiple-value-bind (k digits)
	  (uscale-printer:uscale-float-digits f)
	(let* ((v (rational f))
	       (half (/ (expt 2 e) 2))
	       (low (- v (if (and (= m (ash 1 (1- (float-digits f))))
				  (> e min-e))
			     (/ half 2)
			     half)))
	       (high (+ v half))
	       (unit (expt 10 (- k (length digits))))
	       (ten (* 10 unit))
	       (x (digits-value k digits)))
	  (flet ((inside (x)
		   (if (evenp m)
		       (<= low x high)
		       (< low x high)))
		 (distance (x)
		   (abs (- x v))))
	    (and (inside x)
		 ;; No multiple of the next power of 10 works, so nothing
		 ;; is shorter.
		 (not (inside (* ten (floor v ten))))
		 (not (inside (* ten (ceiling v ten))))
		 ;; Neither neighbor is a better choice.
		 (notany #'(lambda (y)
			     (and (inside y)
				  (< (distance y) (distance x))))
			 (list (- x unit) (+ x unit))))))))))

(defun fixed-digits-p (f places)
  "True if USCALE-FIXED-DIGITS rounds F correctly to PLACES digits, or
  returns the shortest digits of F if there are fewer."
  (multiple-value-bind (k digits)
      (uscale-printer:uscale-float-digits f)
    (let* ((position (- k places))
	   (unit (expt 10 position))
	   (expected (if (<= (length digits) places)
			 (digits-value k digits)
			 (* unit (round (rational f) unit)))))
      (multiple-value-bind (new-k new-digits)
	  (uscale-printer:uscale-fixed-digits f position nil)
	(if (zerop expected)
	    (<= new-k position)
	    (= (digits-value new-k new-digits) expected))))))

(defun digits-string-p (d)
  "True if DIGITS-STRING returns the decimal digits of the positive integer
  D without trailing zeros, and where the decimal point goes."
  (multiple-value-bind (k digits)
      (uscale-printer::digits-string (ldb (byte 32 32) d)
				     (ldb (byte 32 0) d)
				     0)
    (let ((expected (format nil "~D" d)))
      (and (= k (length expected))
	   (string= digits (string-right-trim "0" expected))))))

;; The functions below can be called with a larger COUNT to run more tests
;; by hand, as in (uscale-tests::check-shortest-random 1000000).  They
;; return a list of the arguments that failed, so NIL means that everything
;; passed.

(defun find-failures (count generator predicate)
  "Call GENERATOR COUNT times, and PREDICATE on the values it returns.
  Returns a list of the values for which PREDICATE is false, but stops
  after 10 of them."
  (let ((failures '()))
    (dotimes (i count)
      (let ((args (multiple-value-list (funcall generator))))
	(unless (apply predicate args)
	  (push args failures)
	  (when (= (length failures) 10)
	    (return)))))
    (nreverse failures)))

(defun check-shortest-random (&optional (count 100000))
  "Check the shortest digits of COUNT random doubles and singles."
  (append (find-failures count #'random-double #'shortest-digits-p)
	  (find-failures count #'random-single #'shortest-digits-p)))

(defun check-shortest-decimals (&optional (count 100000))
  "Check the shortest digits of COUNT doubles and singles that are close to
  short decimals, so there are zeros to remove."
  (loop for type in '(double-float single-float)
	append (find-failures count
			      #'(lambda ()
				  (coerce (* (1+ (random 100000))
					     (expt 10 (- (random 30) 15)))
					  type))
			      #'shortest-digits-p)))

(defun check-shortest-powers-of-2 ()
  "Check the shortest digits of every power of 2.  These are special because
  the next smaller float is closer than the next larger one."
  (append (loop for k from -1074 to 1023
		for d = (scale-float 1d0 k)
		unless (shortest-digits-p d)
		  collect d)
	  (loop for k from -149 to 127
		for s = (scale-float 1f0 k)
		unless (shortest-digits-p s)
		  collect s)))

(defun check-fixed-random (&optional (count 100000))
  "Check rounding COUNT random doubles and singles to 0 to 19 digits."
  (append (find-failures count
			 #'(lambda ()
			     (values (random-double) (random 20)))
			 #'fixed-digits-p)
	  (find-failures count
			 #'(lambda ()
			     (values (random-single) (random 20)))
			 #'fixed-digits-p)))

(defun check-fixed-ties (&optional (count 100000))
  "Check rounding COUNT small multiples of 1/256, many of which are exactly
  halfway between two decimals."
  (find-failures count
		 #'(lambda ()
		     (values (/ (1+ (random 100000)) 256d0) (random 8)))
		 #'fixed-digits-p))

(defun check-digits-string (&optional (count 100000))
  "Check DIGITS-STRING with COUNT random integers of 1 to 18 digits."
  (find-failures count
		 #'(lambda ()
		     (1+ (random (1- (expt 10 (1+ (random 18)))))))
		 #'digits-string-p))

;; This file is usually loaded as source.
(mapc #'compile
      '(random-double random-single digits-value shortest-digits-p
	fixed-digits-p digits-string-p find-failures
	check-shortest-random check-shortest-decimals
	check-shortest-powers-of-2 check-fixed-random check-fixed-ties
	check-digits-string))

#-amd64
(define-test uscale.shortest
    (:tag :printer)
  (assert-equal '() (check-shortest-random 10000))
  (assert-equal '() (check-shortest-decimals 10000))
  (assert-equal '() (check-shortest-powers-of-2)))

#-amd64
(define-test uscale.fixed
    (:tag :printer)
  (assert-equal '() (check-fixed-random 10000))
  (assert-equal '() (check-fixed-ties 10000)))

#-amd64
(define-test uscale.digits-string
    (:tag :printer)
  (assert-equal '() (check-digits-string 10000))
  (dotimes (n 18)
    (assert-true (digits-string-p (expt 10 n)))
    (assert-true (digits-string-p (1- (expt 10 (1+ n))))))
  ;; Where D stops being a fixnum, and stops fitting in 32 bits.
  (dolist (n '(29 32))
    (assert-true (digits-string-p (1- (ash 1 n))))
    (assert-true (digits-string-p (ash 1 n)))))

#-amd64
(define-test uscale.format
    (:tag :printer)
  (let ((*read-default-float-format* 'single-float))
    ;; Ties are rounded to even.
    (assert-equal "3503205.2" (prin1-to-string 3503205.25f0))
    (assert-equal "0.12" (format nil "~,2F" 0.125d0))
    (assert-equal "0.38" (format nil "~,2F" 0.375d0))
    (assert-equal "1.2d+0" (format nil "~,1E" 1.25d0))
    ;; Burger-Dybvig dropped the last digit of this.
    (assert-equal "92548616.0" (format nil "~10F" 92548616f0))
    ;; Zeros are printed after the shortest digits.
    (assert-equal "0.10000000000000000000" (format nil "~,20F" 0.1d0))
    ;; Rounding changes the exponent.
    (assert-equal "1.000d+1" (format nil "~,3E" 9.9996d0))
    (assert-equal "1.0d+23" (format nil "~E" 1d23))))
