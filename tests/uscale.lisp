;; Tests of the uscale float printer and reader.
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

(defun correct-parse-p (d p format)
  "True if PARSE returns the closest float of type FORMAT to D*10^P, with
  ties to even.  D*10^P must not overflow or underflow to zero."
  (let ((f (uscale-printer::parse d p format))
	(v (* d (expt 10 p)))
	(min-e (ecase format
		 (single-float -149)
		 (double-float -1074))))
    (when (typep f format)
      (multiple-value-bind (m e)
	  (integer-decode-float f)
	;; Undo the normalization of denormals.
	(when (< e min-e)
	  (setf m (ash m (- e min-e)))
	  (setf e min-e))
	(let* ((x (* m (expt 2 e)))
	       (half (expt 2 (1- e)))
	       (high (+ x half))
	       ;; The next smaller float is closer to a power of 2.
	       (low (- x (if (and (= m (ash 1 (1- (float-digits f))))
				  (> e min-e))
			     (/ half 2)
			     half))))
	  (if (evenp m)
	      (<= low v high)
	      (< low v high)))))))

(defun random-decimal (min max)
  "Returns random D and P with D*10^P from 10^(MIN-1) up to 10^MAX, where D
  has 1 to 19 digits."
  (let* ((digits (1+ (random 19)))
	 (low (expt 10 (1- digits))))
    (values (+ low (random (* 9 low)))
	    (- (+ min (random (1+ (- max min))))
	       digits))))

(defun check-parse-decimals (&optional (count 100000))
  "Check PARSE with COUNT random decimals for each of normal doubles,
  denormal doubles, normal singles, and denormal singles."
  (loop for (format min max) in '((double-float -306 308)
				  (double-float -322 -307)
				  (single-float -36 38)
				  (single-float -44 -37))
	append (find-failures count
			      #'(lambda ()
				  (multiple-value-bind (d p)
				      (random-decimal min max)
				    (values d p format)))
			      #'correct-parse-p)))

(defun check-parse-shortest (&optional (count 100000))
  "Check that PARSE returns the same float from the shortest digits of COUNT
  random doubles and singles."
  (flet ((same-float-p (f)
	   (multiple-value-bind (k digits)
	       (uscale-printer:uscale-float-digits f)
	     (eql f (uscale-printer::parse (parse-integer digits)
					   (- k (length digits))
					   (type-of f))))))
    (append (find-failures count #'random-double #'same-float-p)
	    (find-failures count #'random-single #'same-float-p))))

(defun check-parse-halfway (&optional (count 100000))
  "Check PARSE with the 19 digits closest to halfway between two floats, or
  one more or less, for COUNT random doubles and singles.  Rounding these to
  a double-float first often gives the wrong single-float."
  (loop for (format generator) in `((double-float ,#'random-double)
				    (single-float ,#'random-single))
	append (find-failures
		count
		#'(lambda ()
		    (let* ((f (funcall generator))
			   (p (- (uscale-printer:uscale-float-digits f) 19)))
		      (multiple-value-bind (m e)
			  (integer-decode-float f)
			(values (+ (round (* (+ m 1/2) (expt 2 e))
					  (expt 10 p))
				   (- (random 3) 1))
				p
				format))))
		#'correct-parse-p)))

(defun check-parse-ties (&optional (count 100000))
  "Check PARSE with COUNT integers that are exactly halfway between two
  doubles, and COUNT between two singles."
  (loop for (format digits) in '((double-float 53)
				 (single-float 24))
	append (find-failures
		count
		#'(lambda ()
		    ;; An odd integer with one bit too many, times a power
		    ;; of 2.
		    (values (ash (+ (ash 1 digits)
				    1
				    (* 2 (random (ash 1 (1- digits)))))
				 (random 11))
			    0
			    format))
		#'correct-parse-p)))

(defun check-parse-powers ()
  "Check PARSE with the smallest and largest 64-bit integers and every power
  of 10 in the table.  It must return NIL exactly when the result would
  overflow or underflow to zero."
  (loop for (format min max) in `((single-float ,(expt 2 -150)
						,(* (1- (ash 1 25))
						    (expt 2 103)))
				  (double-float ,(expt 2 -1075)
						,(* (1- (ash 1 54))
						    (expt 2 970))))
	append
	(loop for p from uscale-printer::+pow10-min+
		to uscale-printer::+pow10-max+
	      append
	      (loop for d in '(1 #xffffffffffffffff)
		    for v = (* d (expt 10 p))
		    unless (if (< min v max)
			       (correct-parse-p d p format)
			       (null (uscale-printer::parse d p format)))
		      collect (list d p format)))))

;; This file is usually loaded as source.
(mapc #'compile
      '(random-double random-single digits-value shortest-digits-p
	fixed-digits-p digits-string-p find-failures
	check-shortest-random check-shortest-decimals
	check-shortest-powers-of-2 check-fixed-random check-fixed-ties
	check-digits-string correct-parse-p random-decimal
	check-parse-decimals check-parse-shortest check-parse-halfway
	check-parse-ties check-parse-powers))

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

#-amd64
(define-test uscale.read
    (:tag :reader)
  (let ((*read-default-float-format* 'single-float))
    (flet ((check (string expected)
	     (assert-eql expected (read-from-string string))))
      (check "123.456d0" (coerce 123456/1000 'double-float))
      (check "-0.1" (- (coerce 1/10 'single-float)))
      (check "0.0" (kernel:make-single-float 0))
      (check "-0.0d0" (kernel:make-double-float (- (ash 1 31)) 0))
      ;; Exactly halfway, so this is the double just below 10^23.
      (check "1d23" (kernel:make-double-float #x44b52d02 #xc7e14af6))
      ;; Just over halfway between two singles, but exactly halfway if
      ;; rounded to a double first.
      (check "1.000000059604644776" (kernel:make-single-float #x3f800001))
      ;; The largest and smallest floats.
      (check "1.7976931348623157d308" most-positive-double-float)
      (check "3.4028235e38" most-positive-single-float)
      (check "4.9d-324" least-positive-double-float)
      (check "1.4e-45" least-positive-single-float)
      ;; Too many digits for 64 bits.
      (check "3.14159265358979323846264338327950288d0" pi)
      (check "0.1000000000000000000000000000000d0"
	     (coerce 1/10 'double-float)))
    ;; These don't fit in a float.
    (assert-error 'reader-error (read-from-string "1d309"))
    (assert-error 'reader-error (read-from-string "2d308"))
    (assert-error 'reader-error (read-from-string "1e39"))
    (assert-error 'reader-error (read-from-string "1d-400"))
    (assert-error 'reader-error (read-from-string "1d-324"))
    (assert-error 'reader-error (read-from-string "1e-46"))))

#-amd64
(define-test uscale.parse
    (:tag :reader)
  (assert-equal '() (check-parse-decimals 1000))
  (assert-equal '() (check-parse-shortest 1000))
  (assert-equal '() (check-parse-halfway 1000))
  (assert-equal '() (check-parse-ties 1000))
  (assert-equal '() (check-parse-powers)))

;; Numbers as close as 19 digits allow to where the result changes.
#-amd64
(define-test uscale.read.limits
    (:tag :reader)
  (flet ((check-double (string high low)
	   (assert-eql (kernel:make-double-float high low)
		       (read-from-string string)))
	 (check-single (string bits)
	   (assert-eql (kernel:make-single-float bits)
		       (read-from-string string)))
	 (check-error (string)
	   (assert-error 'reader-error (read-from-string string))))
    ;; Overflow
    (check-double "1.797693134862315807d308" #x7fefffff #xffffffff)
    (check-error "1.797693134862315808d308")
    (check-single "3.402823567797336616f38" #x7f7fffff)
    (check-error "3.402823567797336617f38")
    ;; Underflow
    (check-double "2.470328229206232721d-324" 0 1)
    (check-error "2.470328229206232720d-324")
    (check-single "7.006492321624085355f-46" 1)
    (check-error "7.006492321624085354f-46")
    ;; The largest denormal and the smallest normal float
    (check-double "2.2250738585072011d-308" #x000fffff #xffffffff)
    (check-double "2.2250738585072012d-308" #x00100000 0)
    (check-single "1.1754942f-38" #x007fffff)
    (check-single "1.1754943f-38" #x00800000)
    ;; Rounding up to the next power of 2
    (check-double "9007199254740991.5d0" #x43400000 0)
    (check-single "16777215.5f0" #x4b800000)
    ;; The largest integer that fits in 64 bits, and one more
    (check-double "18446744073709551615d0" #x43f00000 0)
    (check-double "18446744073709551616d0" #x43f00000 0)
    ;; The ends of the table of powers of 10, and far beyond them
    (dolist (string '("1d347" "1d348" "1d-348" "1d-349"
		      "1f347" "1f348" "1f-348" "1f-349"
		      "1d99999999999" "1d-99999999999"
		      "1f99999999999" "1f-99999999999"))
      (check-error string))
    (check-double "0d99999999999" 0 0)
    (check-double "0d-99999999999" 0 0)
    ;; Large exponents that are canceled by the digits
    (let ((zeros (make-string 400 :initial-element #\0)))
      (check-double (format nil "0.~A1d401" zeros) #x3ff00000 0)
      (check-double (format nil "1~Ad-400" zeros) #x3ff00000 0)
      (check-double (format nil "~A1.5d0" zeros) #x3ff80000 0)
      (check-double (format nil "1.5~Ad0" zeros) #x3ff80000 0))))
