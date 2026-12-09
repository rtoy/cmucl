;;; Tests for the reader

(defpackage :reader-tests
  (:use :cl :lisp-unit))

(in-package "READER-TESTS")

;; Write INPUT to the master side of a new pty, as if a user had typed
;; it at a terminal, then call FUNCTION with a stream reading from the
;; slave side.  The pty is in canonical mode, so a ^D sends any partial
;; line, and a ^D at the start of a line is an EOF.  Reads that would
;; wait for more input give up after TIMEOUT seconds and return
;; :TIMEOUT.
(defun call-with-terminal-input (input function &key (timeout 2))
  (multiple-value-bind (status master slave)
      (unix:unix-openpty nil nil nil)
    (assert (zerop status) () "openpty failed")
    (let ((terminal (sys:make-fd-stream master :input nil :output t))
	  (stream (sys:make-fd-stream slave :input t :timeout timeout)))
      (unwind-protect
	   (progn
	     (write-string input terminal)
	     (finish-output terminal)
	     (handler-case
		 (let ((*package* (find-package "READER-TESTS")))
		   (funcall function stream))
	       (sys:io-timeout () :timeout)))
	(close stream)
	(close terminal)))))

(defun read-from-terminal (input)
  (call-with-terminal-input input
			    #'(lambda (stream)
				(read stream nil :eof))))

(define-test read-eof-at-terminal
  (:tag :reader)
  ;; One ^D at the start of a line is enough to make READ return.
  (assert-eql :eof (read-from-terminal (format nil "~C" #\^D)))
  ;; After "foo", the first ^D sends the partial line and the second is
  ;; the EOF that ends the token.
  (assert-eql 'foo (read-from-terminal (format nil "foo~C~C" #\^D #\^D)))
  (assert-equal ''foo (read-from-terminal (format nil "'foo~C~C" #\^D #\^D))))

(define-test read-continues-after-eof-at-terminal
  (:tag :reader)
  ;; A terminal EOF is transient: READ reports it once, and later input
  ;; can still be read.
  (assert-equal '(:eof foo)
		(call-with-terminal-input
		 (format nil "~Cfoo~%" #\^D)
		 #'(lambda (stream)
		     (list (read stream nil :eof)
			   (read stream nil :eof))))))

(define-test read-consumes-whitespace-at-terminal
  (:tag :reader)
  ;; READ consumes the whitespace that ends a token, so READ-LINE gets
  ;; the next line.
  (assert-equal '(foo "bar")
		(call-with-terminal-input
		 (format nil "foo~%bar~%")
		 #'(lambda (stream)
		     (list (read stream)
			   (read-line stream))))))
